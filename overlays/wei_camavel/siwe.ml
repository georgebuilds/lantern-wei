module Session = Camavel_http.Session
module Session_store = Camavel_http.Session_store
module Request = Camavel_http.Request
module Response = Camavel_http.Response
module Status = Camavel_http.Status
module Router = Camavel_http.Router
module Route = Camavel_shared.Route
module Csrf = Camavel_http.Csrf
module Rate_limit = Camavel_http.Rate_limit
module Siwe_message = Wei.Siwe

type error =
  | Invalid_body of string
  | Invalid_message of Wei.Siwe.error
  | Missing_nonce
  | Invalid_nonce_state of string
  | Expired_nonce
  | Nonce_claimed
  | Nonce_store_error of string
  | Verification of Wei_eio.Siwe.error
  | Unlinked_wallet of Wei.Address.t
  | Wallet_linked_elsewhere
  | Account_store_error of string

let pp_error formatter = function
  | Invalid_body reason ->
      Format.fprintf formatter "Invalid SIWE request body: %s" reason
  | Invalid_message error ->
      Format.fprintf formatter "Invalid SIWE message: %a" Wei.Siwe.pp_error
        error
  | Missing_nonce ->
      Format.pp_print_string formatter "No SIWE nonce is pending in the session"
  | Invalid_nonce_state reason ->
      Format.fprintf formatter "Invalid SIWE nonce state: %s" reason
  | Expired_nonce -> Format.pp_print_string formatter "The SIWE nonce expired"
  | Nonce_claimed ->
      Format.pp_print_string formatter
        "The SIWE nonce was already used or has expired"
  | Nonce_store_error _ ->
      Format.pp_print_string formatter
        "The SIWE nonce claim store is unavailable"
  | Verification error -> Wei_eio.Siwe.pp_error formatter error
  | Unlinked_wallet address ->
      Format.fprintf formatter "The wallet %a is not linked to an account"
        Wei.Address.pp address
  | Wallet_linked_elsewhere ->
      Format.pp_print_string formatter
        "The wallet is already linked to a different account"
  | Account_store_error reason ->
      Format.fprintf formatter "Account store error: %s" reason

let error_to_string error = Format.asprintf "%a" pp_error error
let rng_mutex = Mutex.create ()

let ensure_rng () =
  match Mirage_crypto_rng.default_generator () with
  | _ -> ()
  | exception Mirage_crypto_rng.No_default_generator ->
      Mutex.lock rng_mutex;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock rng_mutex)
        (fun () ->
          match Mirage_crypto_rng.default_generator () with
          | _ -> ()
          | exception Mirage_crypto_rng.No_default_generator ->
              Mirage_crypto_rng_unix.use_default ())

let random_nonce () =
  ensure_rng ();
  let encoded = Wei.Hex.encode (Mirage_crypto_rng.generate 16) in
  String.sub encoded 2 (String.length encoded - 2)

module Client = struct
  type verify_fn =
    address:Wei.Address.t ->
    digest:Wei.Hash.t ->
    signature:string ->
    (bool, Wei.Error.t) result

  type t = { verify_eip1271 : verify_fn }

  let of_fun verify_eip1271 = { verify_eip1271 }

  let verify t ~address ~digest ~signature =
    t.verify_eip1271 ~address ~digest ~signature

  let provider provider : t =
    {
      verify_eip1271 =
        (fun ~address ~digest ~signature ->
          Wei_eio.Eip1271.verify provider ~address ~digest ~signature);
    }
end

type accounts = {
  find_principal :
    Wei.Address.t -> (Camavel_http.Session.Principal.t option, string) result;
  link_wallet :
    principal:Camavel_http.Session.Principal.t ->
    address:Wei.Address.t ->
    (unit, [ `Already_linked | `Store_error of string ]) result;
}

type pending = { nonce : string; created_at_s : float }
type nonce_claim = nonce:string -> expires_at_s:float -> (bool, string) result

type t = {
  client : Client.t;
  accounts : accounts;
  claim_nonce : nonce_claim;
  domain : string;
  uri : string;
  chain_id : Z.t;
  chain_id_u256 : Wei.U256.t;
  nonce_ttl_s : int;
  time_skew_s : int;
  session_key : string;
  now : unit -> float;
  nonce_rate_limit : Camavel_http.Middleware.t;
  verify_rate_limit : Camavel_http.Middleware.t;
}

let default_nonce_ttl_s = 600
let default_session_key = "_wei_camavel.siwe.pending"

let has_control_or_space text =
  String.exists
    (fun character ->
      let code = Char.code character in
      code <= 0x20 || code = 0x7f)
    text

let validate_domain domain =
  let trimmed = String.trim domain in
  if String.length trimmed = 0 || has_control_or_space trimmed then
    invalid_arg "Wei_camavel.Siwe.create: domain must be non-empty"
  else if
    String.contains trimmed '/'
    || String.contains trimmed '?'
    || String.contains trimmed '#'
  then
    invalid_arg
      "Wei_camavel.Siwe.create: domain must be a bare authority without a path"
  else
    let parsed = Uri.of_string ("https://" ^ trimmed) in
    match Uri.host parsed with
    | None | Some "" ->
        invalid_arg "Wei_camavel.Siwe.create: domain must have a host"
    | Some _ ->
        if Option.is_some (Uri.userinfo parsed) then
          invalid_arg
            "Wei_camavel.Siwe.create: domain must not contain user information"
        else trimmed

let validate_uri uri =
  let trimmed = String.trim uri in
  if String.length trimmed = 0 || has_control_or_space trimmed then
    invalid_arg "Wei_camavel.Siwe.create: uri must be non-empty"
  else
    let parsed = Uri.of_string trimmed in
    match Uri.scheme parsed with
    | None | Some "" ->
        invalid_arg "Wei_camavel.Siwe.create: uri must be absolute"
    | Some _ -> trimmed

let create ?now ?clock ?(nonce_ttl_s = default_nonce_ttl_s) ?(time_skew_s = 60)
    ?(session_key = default_session_key) ?(nonce_rate_limit = 30)
    ?(verify_rate_limit = 20) ?proxies ~rate_limiter ~client ~accounts
    ~claim_nonce ~domain ~uri ~chain_id () =
  if Z.sign chain_id <= 0 then
    invalid_arg "Wei_camavel.Siwe.create: chain_id must be positive";
  let chain_id_u256 =
    match Wei.U256.of_z chain_id with
    | Ok value -> value
    | Error `Out_of_range ->
        invalid_arg "Wei_camavel.Siwe.create: chain_id must fit uint256"
  in
  if nonce_ttl_s < 30 || nonce_ttl_s > 3600 then
    invalid_arg
      "Wei_camavel.Siwe.create: nonce_ttl_s must be between 30 and 3600";
  if time_skew_s < 0 || time_skew_s > 300 then
    invalid_arg "Wei_camavel.Siwe.create: time_skew_s must be between 0 and 300";
  if nonce_rate_limit < 1 || verify_rate_limit < 1 then
    invalid_arg "Wei_camavel.Siwe.create: rate limits must be positive";
  let clean_key = String.trim session_key in
  if String.length clean_key = 0 then
    invalid_arg "Wei_camavel.Siwe.create: session_key must not be empty";
  let domain = validate_domain domain in
  let uri = validate_uri uri in
  let now_fn =
    match (now, clock) with
    | Some fn, _ -> fn
    | None, Some clock -> fun () -> Eio.Time.now clock
    | None, None -> Unix.gettimeofday
  in
  let key_by = Rate_limit.Key_by.ip ?proxies () in
  let nonce_rule =
    Rate_limit.Rule.per_minute ~name:"wei.siwe.nonce" ~limit:nonce_rate_limit
      ~key_by
  in
  let verify_rule =
    Rate_limit.Rule.per_minute ~name:"wei.siwe.verify" ~limit:verify_rate_limit
      ~key_by
  in
  {
    client;
    accounts;
    claim_nonce;
    domain;
    uri;
    chain_id;
    chain_id_u256;
    nonce_ttl_s;
    time_skew_s;
    session_key = clean_key;
    now = now_fn;
    nonce_rate_limit = Rate_limit.middleware ~store:rate_limiter nonce_rule;
    verify_rate_limit = Rate_limit.middleware ~store:rate_limiter verify_rule;
  }

let pending_to_json pending =
  `Assoc
    [
      ("nonce", `String pending.nonce);
      ("createdAt", `Float pending.created_at_s);
    ]

let pending_of_json json =
  match json with
  | `Assoc fields -> (
      match
        (List.assoc_opt "nonce" fields, List.assoc_opt "createdAt" fields)
      with
      | Some (`String nonce), Some (`Float created_at_s) ->
          Ok { nonce; created_at_s }
      | Some (`String nonce), Some (`Int created_at_s) ->
          Ok { nonce; created_at_s = float_of_int created_at_s }
      | _ -> Error "expected nonce and createdAt fields")
  | _ -> Error "expected a JSON object"

let nonce_with_created_at t ~session =
  let nonce = random_nonce () in
  let created_at_s = t.now () in
  let pending = { nonce; created_at_s } in
  Session.put session ~key:t.session_key
    (Yojson.Safe.to_string (pending_to_json pending));
  (nonce, created_at_s)

let nonce t ~session = fst (nonce_with_created_at t ~session)

let resolve_principal t session address =
  match Session.principal session with
  | Some principal -> (
      match t.accounts.link_wallet ~principal ~address with
      | Ok () -> Ok principal
      | Error `Already_linked -> Error Wallet_linked_elsewhere
      | Error (`Store_error reason) -> Error (Account_store_error reason))
  | None -> (
      match t.accounts.find_principal address with
      | Ok (Some principal) -> Ok principal
      | Ok None -> Error (Unlinked_wallet address)
      | Error reason -> Error (Account_store_error reason))

let verify t ~session ~message ~signature =
  let now = t.now () in
  let pending_result =
    match Session.get session ~key:t.session_key with
    | None -> Error Missing_nonce
    | Some raw -> (
        Session.remove session ~key:t.session_key;
        match Yojson.Safe.from_string raw with
        | json -> (
            match pending_of_json json with
            | Ok pending -> Ok pending
            | Error reason -> Error (Invalid_nonce_state reason))
        | exception Yojson.Json_error reason ->
            Error (Invalid_nonce_state reason))
  in
  match pending_result with
  | Error _ as error -> error
  | Ok pending -> (
      if now -. pending.created_at_s > float_of_int t.nonce_ttl_s then
        Error Expired_nonce
      else
        let expires_at_s = pending.created_at_s +. float_of_int t.nonce_ttl_s in
        match t.claim_nonce ~nonce:pending.nonce ~expires_at_s with
        | Error reason -> Error (Nonce_store_error reason)
        | Ok false -> Error Nonce_claimed
        | Ok true -> (
            match Wei.Siwe.parse message with
            | Error error -> Error (Invalid_message error)
            | Ok parsed -> (
                let expectation : Wei_eio.Siwe.expectation =
                  {
                    domain = t.domain;
                    uri = t.uri;
                    chain_id = t.chain_id_u256;
                    nonce = pending.nonce;
                    issued_after = pending.created_at_s;
                    now;
                    skew_s = float_of_int t.time_skew_s;
                  }
                in
                match
                  Wei_eio.Siwe.verify ~eip1271:(Client.verify t.client) parsed
                    ~signature expectation
                with
                | Error error -> Error (Verification error)
                | Ok () -> (
                    match
                      resolve_principal t session (Wei.Siwe.address parsed)
                    with
                    | Error _ as error -> error
                    | Ok principal ->
                        Session.regenerate ~rotate_csrf:true session;
                        Session.set_principal session (Some principal);
                        Ok principal))))

let max_body_bytes = 65_536

let no_store response =
  Response.with_header "Cache-Control" "no-store, private" response

let json_error status code message =
  no_store
    (Response.json status
       (`Assoc [ ("error", `String code); ("message", `String message) ]))

let session_key = Session_store.Middleware.session_key
let session_of_request request = Request.attr session_key request

let missing_session_response () =
  json_error Status.internal_server_error "session_middleware_missing"
    "The SIWE routes require Camavel session middleware."

let csrf_guard (env : Camavel.Env.t) session request =
  match
    Csrf.verify ~allowed_origins:env.config.allowed_origins ~session request
  with
  | Ok () -> None
  | Error error -> Some (Csrf.error_response request error)

let error_code = function
  | Invalid_body _ -> "invalid_body"
  | Invalid_message _ -> "invalid_message"
  | Missing_nonce -> "missing_nonce"
  | Invalid_nonce_state _ -> "invalid_nonce_state"
  | Expired_nonce -> "expired_nonce"
  | Nonce_claimed -> "nonce_claimed"
  | Nonce_store_error _ -> "nonce_store_error"
  | Verification error -> Wei_eio.Siwe.error_code error
  | Unlinked_wallet _ -> "unlinked_wallet"
  | Wallet_linked_elsewhere -> "wallet_linked_elsewhere"
  | Account_store_error _ -> "account_store_error"

let error_status = function
  | Invalid_body _ | Invalid_message _ -> Status.bad_request
  | Verification (Wei_eio.Siwe.Signature_check_failed _) ->
      Status.service_unavailable
  | Account_store_error _ | Nonce_store_error _ -> Status.internal_server_error
  | Wallet_linked_elsewhere -> Status.conflict
  | Missing_nonce | Invalid_nonce_state _ | Expired_nonce | Nonce_claimed
  | Verification _ | Unlinked_wallet _ ->
      Status.unauthorized

let public_error_message = function
  | Account_store_error _ -> "The account store is unavailable"
  | Nonce_store_error _ -> "The SIWE nonce claim store is unavailable"
  | Verification (Wei_eio.Siwe.Signature_check_failed _) ->
      "Unable to verify contract signature"
  | error -> error_to_string error

let verify_error_response error =
  json_error (error_status error) (error_code error)
    (public_error_message error)

let principal_json (principal : Session.Principal.t) =
  `Assoc
    [
      ("userId", `String (Camavel_shared.Id.User_id.to_string principal.user_id));
      ("email", `String principal.email);
      ( "emailVerifiedAt",
        match principal.email_verified_at with
        | Some timestamp -> `String timestamp
        | None -> `Null );
    ]

let rfc3339_of_float seconds =
  match Ptime.of_float_s seconds with
  | Some time -> Ptime.to_rfc3339 ~tz_offset_s:0 time
  | None -> ""

let nonce_handler t (env : Camavel.Env.t) _params request =
  match session_of_request request with
  | None -> missing_session_response ()
  | Some session -> (
      match csrf_guard env session request with
      | Some response -> response
      | None ->
          let value, created_at_s = nonce_with_created_at t ~session in
          no_store
            (Response.json Status.ok
               (`Assoc
                  [
                    ("nonce", `String value);
                    ("domain", `String t.domain);
                    ("uri", `String t.uri);
                    ("chainId", `String (Z.to_string t.chain_id));
                    ( "expiresAt",
                      `String
                        (rfc3339_of_float
                           (created_at_s +. float_of_int t.nonce_ttl_s)) );
                  ])))

let max_json_depth = 16

let parse_credentials body =
  if Wei.Json_bounds.exceeds_depth ~max_depth:max_json_depth body then
    Error "invalid JSON body"
  else
    match Yojson.Safe.from_string body with
    | `Assoc fields -> (
        match
          (List.assoc_opt "message" fields, List.assoc_opt "signature" fields)
        with
        | Some (`String message), Some (`String signature) ->
            Ok (message, signature)
        | Some _, _ | _, Some _ -> Error "message and signature must be strings"
        | None, None -> Error "message and signature are required")
    | _ -> Error "expected a JSON object"
    | exception (Yojson.Json_error _ | Yojson.End_of_input | Stack_overflow) ->
        Error "invalid JSON body"

let verify_handler t (env : Camavel.Env.t) _params request =
  match session_of_request request with
  | None -> missing_session_response ()
  | Some session -> (
      match csrf_guard env session request with
      | Some response -> response
      | None -> (
          match Request.read_body ~max_bytes:max_body_bytes request with
          | Error (`Payload_too_large _) ->
              Response.content_too_large_for_request ~max_bytes:max_body_bytes
                request
          | Ok body -> (
              match parse_credentials body with
              | Error reason ->
                  json_error Status.bad_request "invalid_body" reason
              | Ok (message, signature) -> (
                  match verify t ~session ~message ~signature with
                  | Ok principal ->
                      no_store
                        (Response.json Status.ok
                           (`Assoc [ ("principal", principal_json principal) ]))
                  | Error error -> verify_error_response error))))

let nonce_route =
  Route.make ~name:"siwe.nonce" ~group:Route.Group.Api ~meth:Route.Method.POST
    ~access:Route.Auth.Public
    Route.Path.(s "siwe" / "nonce")

let verify_route =
  Route.make ~name:"siwe.verify" ~group:Route.Group.Api ~meth:Route.Method.POST
    ~access:Route.Auth.Public
    Route.Path.(s "siwe" / "verify")

let routes t =
  [
    Router.public ~max_body_bytes ~csrf_policy:Csrf.Enforce
      ~middleware:[ t.nonce_rate_limit ] nonce_route (nonce_handler t);
    Router.public ~max_body_bytes ~csrf_policy:Csrf.Enforce
      ~middleware:[ t.verify_rate_limit ] verify_route (verify_handler t);
  ]
