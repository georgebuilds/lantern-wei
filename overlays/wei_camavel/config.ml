module Source = Camavel.Config.Source
module Boot_error = Camavel.Config.Boot_error
module App_env = Camavel.Config.App_env

type signer = { keystore_path : string; password_file : string }

type t = {
  rpc_urls : Camavel_http.Secret.t list;
  chain_id : Z.t;
  siwe_domain : string option;
  signer : signer option;
}

type error = Boot_error.t

let issue ~key ~code message = Error [ { Boot_error.key; code; message } ]

let has_control_or_space text =
  String.exists
    (fun c ->
      Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\r'
      || Char.equal c '\n'
      || Char.code c < 0x20
      || Char.code c = 0x7f)
    text

let app_env_of_source source =
  match Source.get source "APP_ENV" with
  | None -> Ok App_env.Development
  | Some raw -> (
      match App_env.of_string (String.trim raw) with
      | Ok env -> Ok env
      | Error message -> issue ~key:"APP_ENV" ~code:"invalid_app_env" message)

let decode_rpc_urls source =
  match Source.require_nonempty source ~key:"WEI_RPC_URLS" with
  | Error _ as error -> error
  | Ok raw ->
      let parts = String.split_on_char ',' raw |> List.map String.trim in
      let invalid reason =
        issue ~key:"WEI_RPC_URLS" ~code:"invalid_rpc_url"
          (Printf.sprintf "WEI_RPC_URLS: %s" reason)
      in
      let rec build acc = function
        | [] ->
            if acc = [] then invalid "at least one endpoint is required"
            else Ok (List.rev acc)
        | "" :: _ -> invalid "empty endpoint in the comma-separated list"
        | part :: _ when has_control_or_space part ->
            invalid (Printf.sprintf "endpoint %S contains whitespace" part)
        | part :: rest -> (
            let uri = Uri.of_string part in
            let scheme =
              match Uri.scheme uri with
              | Some scheme -> String.lowercase_ascii scheme
              | None -> ""
            in
            if
              (not (String.equal scheme "http"))
              && not (String.equal scheme "https")
            then
              invalid (Printf.sprintf "endpoint %S must use http or https" part)
            else
              match Uri.host uri with
              | None | Some "" ->
                  invalid (Printf.sprintf "endpoint %S has no host" part)
              | Some _ -> (
                  match Camavel_http.Secret.of_nonempty_token part with
                  | Ok secret -> build (secret :: acc) rest
                  | Error `Empty ->
                      invalid "empty endpoint in the comma-separated list"))
      in
      build [] parts

let decode_chain_id source =
  match Source.require_nonempty source ~key:"WEI_CHAIN_ID" with
  | Error _ as error -> error
  | Ok raw -> (
      let parsed =
        try Some (Z.of_string raw) with Invalid_argument _ -> None
      in
      match parsed with
      | Some value when Z.sign value > 0 && Z.numbits value <= 256 -> Ok value
      | Some _ ->
          issue ~key:"WEI_CHAIN_ID" ~code:"invalid_chain_id"
            "WEI_CHAIN_ID must be a positive decimal integer below 2^256"
      | None ->
          issue ~key:"WEI_CHAIN_ID" ~code:"invalid_chain_id"
            (Printf.sprintf "WEI_CHAIN_ID must be a decimal integer (got %S)"
               raw))

let validate_domain domain =
  let invalid reason =
    issue ~key:"WEI_SIWE_DOMAIN" ~code:"invalid_siwe_domain"
      (Printf.sprintf "WEI_SIWE_DOMAIN: %s" reason)
  in
  if has_control_or_space domain then invalid "the domain contains whitespace"
  else if
    String.contains domain '/' || String.contains domain '?'
    || String.contains domain '#'
  then invalid "the domain must be a bare authority without a path"
  else
    let uri = Uri.of_string ("https://" ^ domain) in
    match Uri.host uri with
    | None | Some "" -> invalid "the domain has no host"
    | Some _ ->
        if Option.is_some (Uri.userinfo uri) then
          invalid "the domain must not contain user information"
        else if not (String.equal (Uri.path uri) "") then
          invalid "the domain must not contain a path"
        else if Uri.query uri <> [] then
          invalid "the domain must not contain a query"
        else if Option.is_some (Uri.fragment uri) then
          invalid "the domain must not contain a fragment"
        else Ok domain

let decode_siwe_domain ~app_env source =
  match Source.optional_nonempty source ~key:"WEI_SIWE_DOMAIN" with
  | Some domain -> (
      match validate_domain domain with
      | Ok domain -> Ok (Some domain)
      | Error _ as error -> error)
  | None ->
      if App_env.equal app_env App_env.Production then
        issue ~key:"WEI_SIWE_DOMAIN" ~code:"missing_required"
          "WEI_SIWE_DOMAIN is required in production"
      else Ok None

let decode_signer source =
  let keystore = Source.optional_nonempty source ~key:"WEI_SIGNER_KEYSTORE" in
  let password =
    Source.optional_nonempty source ~key:"WEI_SIGNER_PASSWORD_FILE"
  in
  match (keystore, password) with
  | None, None -> Ok None
  | Some keystore_path, Some password_file ->
      Ok (Some { keystore_path; password_file })
  | Some _, None ->
      issue ~key:"WEI_SIGNER_PASSWORD_FILE" ~code:"missing_required"
        "WEI_SIGNER_PASSWORD_FILE is required when WEI_SIGNER_KEYSTORE is set"
  | None, Some _ ->
      issue ~key:"WEI_SIGNER_KEYSTORE" ~code:"missing_required"
        "WEI_SIGNER_KEYSTORE is required when WEI_SIGNER_PASSWORD_FILE is set"

let reject_raw_private_keys source =
  let keys =
    [ "WEI_PRIVATE_KEY"; "WEI_SIGNER_PRIVATE_KEY" ]
    |> List.filter (fun key ->
        Option.is_some (Source.optional_nonempty source ~key))
  in
  match keys with
  | [] -> Ok ()
  | keys ->
      Error
        (List.map
           (fun key ->
             {
               Boot_error.key;
               code = "raw_private_key_unsupported";
               message =
                 Printf.sprintf
                   "%s is not supported; configure WEI_SIGNER_KEYSTORE and \
                    WEI_SIGNER_PASSWORD_FILE instead"
                   key;
             })
           keys)

let decode_with app_env source =
  let open Source.Syntax in
  let+ () = reject_raw_private_keys source
  and+ rpc_urls = decode_rpc_urls source
  and+ chain_id = decode_chain_id source
  and+ siwe_domain = decode_siwe_domain ~app_env source
  and+ signer = decode_signer source in
  { rpc_urls; chain_id; siwe_domain; signer }

let decode ?app_env source =
  match app_env with
  | Some app_env -> decode_with app_env source
  | None -> (
      match app_env_of_source source with
      | Ok app_env -> decode_with app_env source
      | Error _ as error -> error)

let load ?dotenv ?env ?app_env () =
  let env = Option.value env ~default:Sys.getenv_opt in
  decode ?app_env (Source.make ?dotenv ~env ())

let rpc_urls config = config.rpc_urls
let chain_id config = config.chain_id
let siwe_domain config = config.siwe_domain
let signer config = config.signer

let pp formatter config =
  Format.fprintf formatter
    "{ rpc_urls = <REDACTED x%d>; chain_id = %s; siwe_domain = %a; signer = %b \
     }"
    (List.length config.rpc_urls)
    (Z.to_string config.chain_id)
    (fun formatter -> function
      | None -> Format.pp_print_string formatter "<none>"
      | Some domain -> Format.pp_print_string formatter domain)
    config.siwe_domain
    (Option.is_some config.signer)

let transport ~net ~clock config =
  let build index secret =
    let uri = Uri.of_string (Camavel_http.Secret.expose_for_crypto secret) in
    let name = Printf.sprintf "rpc-%d" index in
    match Wei_eio.Transport.http ~net ~clock ~name uri with
    | transport -> Ok transport
    | exception Invalid_argument message ->
        Error (Printf.sprintf "%s: %s" name message)
  in
  let rec build_all index acc = function
    | [] -> Ok (List.rev acc)
    | secret :: rest -> (
        match build index secret with
        | Ok transport -> build_all (index + 1) (transport :: acc) rest
        | Error _ as error -> error)
  in
  match build_all 1 [] config.rpc_urls with
  | Ok [] -> Error "no RPC endpoints are configured"
  | Ok transports -> Ok (Wei_eio.Transport.fallback transports)
  | Error _ as error -> error

let provider config transport =
  Wei_eio.Provider.create ~chain_id:config.chain_id transport
