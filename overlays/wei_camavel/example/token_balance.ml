(* A small read-only Camavel page that shows an ERC-20 balance.

   This is the real application required by the release path: it uses the
   browser-facing Camavel HTTP and HTML modules and the typed Wei call and Eio
   provider stack. It never writes to the chain. *)

module H = Camavel_html
module Server = Camavel_http.Server
module Response = Camavel_http.Response
module Request = Camavel_http.Request
module Status = Camavel_http.Status

let getenv name =
  match Sys.getenv_opt name with
  | Some value when String.trim value <> "" -> Some (String.trim value)
  | _ -> None

let required name =
  match getenv name with
  | Some value -> value
  | None -> failwith (name ^ " is required")

let address name text =
  match Wei.Address.of_string text with
  | Ok value -> value
  | Error error ->
      failwith
        (Format.asprintf "invalid %s: %a" name Wei.Address.pp_error error)

let chain_id () =
  match getenv "WEI_CHAIN_ID" with
  | None -> None
  | Some text -> (
      match Z.of_string text with
      | value when Z.sign value > 0 -> Some value
      | _ -> failwith "WEI_CHAIN_ID must be a positive decimal integer")

let balance_of token holder : ([ `View ], Wei.U256.t) Wei.Call.t =
  let selector = Wei.Abi.selector "balanceOf" Wei.Abi.[ Wei.Abi.Address ] in
  let selector_hex =
    Wei.Abi.selector_hex "balanceOf" Wei.Abi.[ Wei.Abi.Address ]
  in
  Wei.Call.make ~target:token ~name:"balanceOf" ~selector:selector_hex
    ~encode:(fun () ->
      Wei.Abi.encode_call ~selector Wei.Abi.[ Wei.Abi.Address ] holder)
    ~decode:(Wei.Abi.decode Wei.Abi.uint256)

let page ~chain_id ~token ~holder ~balance =
  let open H in
  document
    (el "html"
       [ attr "lang" "en" ]
       [
         el "head" []
           [
             void_el "meta" [ attr "charset" "utf-8" ];
             void_el "meta"
               [
                 attr "name" "viewport";
                 attr "content" "width=device-width, initial-scale=1";
               ];
             title [] [ txt "wei token balance" ];
           ];
         el "body" []
           [
             el "main"
               [ attr "style" "max-width: 40rem; margin: 3rem auto" ]
               [
                 el "h1" [] [ txt "ERC-20 token balance" ];
                 el "p" [] [ txt ("Chain id: " ^ Z.to_string chain_id) ];
                 el "p" [] [ txt ("Token: " ^ Wei.Address.to_checksum token) ];
                 el "p" [] [ txt ("Holder: " ^ Wei.Address.to_checksum holder) ];
                 el "p"
                   [ attr "id" "balance"; attr "data-testid" "balance" ]
                   [ txt (Wei.U256.to_string balance) ];
                 el "p" []
                   [
                     txt
                       "Read-only page served by Camavel_http and decoded by \
                        wei_eio.Provider.read.";
                   ];
               ];
           ];
       ])

let handler ~provider ~token ~holder ~chain_id request =
  try
    match (Request.meth request, Request.path request) with
    | GET, "/" -> (
        match Wei_eio.Provider.read provider (balance_of token holder) with
        | Ok balance ->
            Response.html Status.ok (page ~chain_id ~token ~holder ~balance)
        | Error error ->
            Response.text Status.internal_server_error
              (Format.asprintf "balance read failed: %a" Wei.Error.pp error))
    | GET, "/healthz" -> Response.text Status.ok "ok"
    | _ -> Response.text Status.not_found "not found"
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | Eio.Exn.Multiple _ as exn -> raise exn
  | exn ->
      prerr_endline ("token balance page: " ^ Printexc.to_string exn);
      Response.text Status.internal_server_error "internal error"

let () =
  let rpc_url = required "WEI_RPC_URL" in
  let token = address "WEI_TOKEN" (required "WEI_TOKEN") in
  let holder = address "WEI_HOLDER" (required "WEI_HOLDER") in
  let port =
    match getenv "PORT" with None -> 8080 | Some text -> int_of_string text
  in
  let expected_chain_id = chain_id () in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let transport =
    Wei_eio.Transport.http ~net:env#net ~clock:env#clock (Uri.of_string rpc_url)
  in
  let provider =
    match Wei_eio.Provider.create ?chain_id:expected_chain_id transport with
    | Ok provider -> provider
    | Error error ->
        failwith (Format.asprintf "provider: %a" Wei.Error.pp error)
  in
  let chain_id = Wei_eio.Provider.chain_id provider in
  let handler = handler ~provider ~token ~holder ~chain_id in
  let stop = Server.install_signal_stop ~sw ~clock:env#clock () in
  Server.serve ~sw ~env ~config:Server.Config.default
    ~bind:(`Tcp ("127.0.0.1", port))
    ~stop
    ~on_ready:(fun () ->
      Printf.printf "token balance page: http://127.0.0.1:%d/\n%!" port)
    handler
