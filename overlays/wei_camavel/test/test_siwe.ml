module Siwe = Wei_camavel.Siwe
module Session = Camavel_http.Session
module Session_store = Camavel_http.Session_store
module Router = Camavel_http.Router
module Route = Camavel_shared.Route
module Response = Camavel_http.Response
module Rate_limit = Camavel_http.Rate_limit
module Test_client = Camavel_test.Test_client
module Env_mock = Camavel_test.Env_mock
module Db_harness = Camavel_test.Db_harness

let key_of_hex text =
  match Wei.Signature.secret_key_of_hex text with
  | Ok key -> key
  | Error error -> Alcotest.failf "invalid key: %a" Wei.Signature.pp_error error

let wallet_key =
  key_of_hex
    "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"

let other_key =
  key_of_hex
    "0x0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

let wallet = Wei.Signature.address wallet_key
let other_wallet = Wei.Signature.address other_key

let contract_wallet =
  match Wei.Address.of_string "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed" with
  | Ok address -> address
  | Error error ->
      Alcotest.failf "invalid address: %a" Wei.Address.pp_error error

let user_id text =
  match Camavel_shared.Id.User_id.of_string text with
  | Ok value -> value
  | Error message -> Alcotest.failf "invalid user id: %s" message

let principal email =
  {
    Session.Principal.user_id = user_id email;
    email = email ^ "@example.com";
    email_verified_at = Some "2026-01-01T00:00:00Z";
  }

type account_store = {
  links : (string, Session.Principal.t) Hashtbl.t;
  mutable link_calls : int;
}

let make_store () = { links = Hashtbl.create 8; link_calls = 0 }

let accounts store =
  {
    Siwe.find_principal =
      (fun address ->
        Ok (Hashtbl.find_opt store.links (Wei.Address.to_hex address)));
    link_wallet =
      (fun ~principal:target ~address ->
        store.link_calls <- store.link_calls + 1;
        let key = Wei.Address.to_hex address in
        match Hashtbl.find_opt store.links key with
        | Some existing
          when Camavel_shared.Id.User_id.equal existing.user_id target.user_id
          ->
            Ok ()
        | Some _ -> Error `Already_linked
        | None ->
            Hashtbl.replace store.links key target;
            Ok ());
  }

let fixed_now =
  match Ptime.of_rfc3339 "2026-01-02T03:04:05Z" with
  | Ok (time, _, _) -> Ptime.to_float_s time
  | Error _ -> failwith "invalid fixed time"

let issued_at = "2026-01-02T03:04:05Z"

let chain_id =
  match Wei.U256.of_int 1 with
  | Ok value -> value
  | Error _ -> failwith "invalid chain id"

let make_message ?expiration_time ?not_before ~nonce ~address () =
  match
    Wei.Siwe.make ~domain:"app.example.com" ~address
      ~uri:"https://app.example.com/siwe" ~chain_id ~nonce ~issued_at
      ?expiration_time ?not_before ()
  with
  | Ok message -> message
  | Error error ->
      Alcotest.failf "invalid SIWE message: %a" Wei.Siwe.pp_error error

let sign_message key message =
  Wei.Siwe.sign key message |> Wei.Signature.to_bytes |> Wei.Hex.encode

let contains text needle =
  let rec loop index =
    index + String.length needle <= String.length text
    && (String.equal (String.sub text index (String.length needle)) needle
       || loop (index + 1))
  in
  String.length needle = 0 || loop 0

let memory_claim_store () =
  let claimed = Hashtbl.create 8 in
  let mutex = Mutex.create () in
  fun ~nonce ~expires_at_s:_ ->
    Mutex.lock mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock mutex)
      (fun () ->
        if Hashtbl.mem claimed nonce then Ok false
        else (
          Hashtbl.replace claimed nonce ();
          Ok true))

let create_siwe harness ?(nonce_rate_limit = 30) ?(verify_rate_limit = 20)
    ?claim_nonce ~client ~accounts () =
  let claim_nonce =
    match claim_nonce with Some claim -> claim | None -> memory_claim_store ()
  in
  Siwe.create
    ~now:(fun () -> Env_mock.now harness)
    ~rate_limiter:harness.Env_mock.env.rate_limiter ~client ~accounts
    ~claim_nonce ~domain:"app.example.com" ~uri:"https://app.example.com/siwe"
    ~chain_id:Z.one ~nonce_rate_limit ~verify_rate_limit ()

let clock harness =
  (harness.Env_mock.mock_clock :> float Eio.Time.clock_ty Eio.Resource.t)

let new_session harness =
  harness.Env_mock.env.sessions.Session.Store.load_or_create
    ~clock:(clock harness) ~cookie_value:None

let failing_client () =
  Siwe.Client.of_fun (fun ~address:_ ~digest:_ ~signature:_ ->
      Alcotest.fail "the EIP-1271 client must not be called")

let database_claim_store pool =
  let insert =
    Caqti_request.Infix.(
      Caqti_type.(t2 string float) ->? Caqti_type.(t2 string float))
      "INSERT INTO siwe_nonce_claims (nonce, expires_at) VALUES (?, ?) ON \
       CONFLICT (nonce) DO NOTHING RETURNING nonce, expires_at"
  in
  fun ~nonce ~expires_at_s ->
    try
      match
        Camavel_db.Query.On_pool.find_opt ~name:"test.siwe.claim_nonce" pool
          insert (nonce, expires_at_s)
      with
      | Some _ -> Ok true
      | None -> Ok false
    with error -> Error (Printexc.to_string error)

let test_clock () =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock fixed_now;
  (clock :> float Eio.Time.clock_ty Eio.Resource.t)

let build_siwe ~clock ~claim =
  let account_store = make_store () in
  Hashtbl.replace account_store.links
    (Wei.Address.to_hex wallet)
    (principal "alice");
  let rate_limiter = Rate_limit.Store.in_memory ~clock () in
  let siwe =
    Siwe.create
      ~now:(fun () -> fixed_now)
      ~rate_limiter ~client:(failing_client ())
      ~accounts:(accounts account_store) ~claim_nonce:claim
      ~domain:"app.example.com" ~uri:"https://app.example.com/siwe"
      ~chain_id:Z.one ()
  in
  (siwe, account_store)

let run_replay_scenario ~clock ~store ~claim ~concurrent label =
  let siwe, _account_store = build_siwe ~clock ~claim in
  let load cookie =
    store.Session.Store.load_or_create ~clock ~cookie_value:cookie
  in
  let save session =
    match store.Session.Store.persist ~clock session with
    | Ok cookie -> cookie
    | Error _ -> Alcotest.failf "%s: session persist failed" label
  in
  let session = load None in
  let nonce = Siwe.nonce siwe ~session in
  let cookie = Some (save session) in
  let message = make_message ~nonce ~address:wallet () in
  let signature = sign_message wallet_key message in
  let text = Wei.Siwe.to_string message in
  let verify session = Siwe.verify siwe ~session ~message:text ~signature in
  let expect_claimed which = function
    | Error Siwe.Nonce_claimed -> ()
    | Error error ->
        Alcotest.failf "%s %s: unexpected error: %a" label which Siwe.pp_error
          error
    | Ok _ -> Alcotest.failf "%s %s: the replay was accepted" label which
  in
  if concurrent then (
    let first = load cookie in
    let second = load cookie in
    let results = [ verify first; verify second ] in
    let successes =
      List.filter (function Ok _ -> true | Error _ -> false) results
    in
    Alcotest.(check int)
      (label ^ ": exactly one concurrent verify succeeds")
      1 (List.length successes);
    List.iter
      (function
        | Ok _ -> ()
        | Error _ as result -> expect_claimed "concurrent verify" result)
      results)
  else (
    (match verify (load cookie) with
    | Ok _ -> ()
    | Error error ->
        Alcotest.failf "%s: first verify failed: %a" label Siwe.pp_error error);
    expect_claimed "second verify" (verify (load cookie)))

let test_claim_store_failure_fails_closed () =
  Eio_main.run @@ fun _env ->
  let clock = test_clock () in
  let store = Session_store.in_memory ~cookie_name:"camavel_session" () in
  let claim ~nonce:_ ~expires_at_s:_ = Error "store unavailable" in
  let siwe, _account_store = build_siwe ~clock ~claim in
  let session = store.Session.Store.load_or_create ~clock ~cookie_value:None in
  let nonce = Siwe.nonce siwe ~session in
  let message = make_message ~nonce ~address:wallet () in
  let signature = sign_message wallet_key message in
  (match
     Siwe.verify siwe ~session ~message:(Wei.Siwe.to_string message) ~signature
   with
  | Error (Siwe.Nonce_store_error _) -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
  | Ok _ -> Alcotest.fail "a failing claim store must reject the login");
  let message =
    Siwe.error_to_string (Siwe.Nonce_store_error "store unavailable")
  in
  Alcotest.(check bool)
    "the public error is non-empty" true
    (String.length message > 0);
  Alcotest.(check bool)
    "the store reason is not echoed in the public error" false
    (contains message "store unavailable");
  Alcotest.(check bool)
    "no principal is set on a claim failure" true
    (Option.is_none (Session.principal session))

let test_replay_cookie_store () =
  Eio_main.run @@ fun _env ->
  let clock = test_clock () in
  let codec =
    Session.Codec.create ~key_material:(String.make 32 'k')
      ~cookie_name:"camavel_session" ~ttl_s:7200 ()
  in
  let store =
    Session_store.cookie_aead ~codec ~cookie_name:"camavel_session" ()
  in
  let claim = memory_claim_store () in
  run_replay_scenario ~clock ~store ~claim ~concurrent:false "cookie sequential";
  run_replay_scenario ~clock ~store ~claim ~concurrent:true "cookie concurrent"

let test_replay_memory_store () =
  Eio_main.run @@ fun _env ->
  let clock = test_clock () in
  let store = Session_store.in_memory ~cookie_name:"camavel_session" () in
  let claim = memory_claim_store () in
  run_replay_scenario ~clock ~store ~claim ~concurrent:false "memory sequential";
  run_replay_scenario ~clock ~store ~claim ~concurrent:true "memory concurrent"

let run_database_replay pool =
  let clock = test_clock () in
  let store = Session_store.database ~pool ~cookie_name:"camavel_session" () in
  let claim = database_claim_store pool in
  run_replay_scenario ~clock ~store ~claim ~concurrent:false
    "database sequential";
  run_replay_scenario ~clock ~store ~claim ~concurrent:true
    "database concurrent"

let test_linked_wallet_login () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      Hashtbl.replace store.links
        (Wei.Address.to_hex wallet)
        (principal "alice");
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      let before_id = Session.id session in
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:wallet () in
      let signature = sign_message wallet_key message in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error error -> Alcotest.failf "verify failed: %a" Siwe.pp_error error
      | Ok authenticated ->
          Alcotest.(check string)
            "the linked account is the principal" "alice@example.com"
            authenticated.email;
          Alcotest.(check bool)
            "session id rotated" true
            (not (String.equal before_id (Session.id session)));
          Alcotest.(check bool)
            "principal stored" true
            (match Session.principal session with
            | Some current ->
                Camavel_shared.Id.User_id.equal current.user_id
                  authenticated.user_id
            | None -> false);
          Alcotest.(check int) "no link call for a login" 0 store.link_calls)

let test_wrong_domain_consumes_nonce () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let message =
        match
          Wei.Siwe.make ~domain:"evil.example.com" ~address:wallet
            ~uri:"https://app.example.com/siwe" ~chain_id ~nonce ~issued_at ()
        with
        | Ok message -> message
        | Error error ->
            Alcotest.failf "invalid message: %a" Wei.Siwe.pp_error error
      in
      let signature = sign_message wallet_key message in
      (match
         Siwe.verify siwe ~session
           ~message:(Wei.Siwe.to_string message)
           ~signature
       with
      | Error
          (Siwe.Verification
             (Wei_eio.Siwe.Domain_mismatch
                { expected = "app.example.com"; actual = "evil.example.com" }))
        ->
          ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "the wrong domain must fail");
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error Siwe.Missing_nonce -> ()
      | Error error ->
          Alcotest.failf "the nonce should be consumed: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "a consumed nonce must not verify twice")

let test_wrong_nonce () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      ignore (Siwe.nonce siwe ~session : string);
      let message = make_message ~nonce:"abcdefgh1234" ~address:wallet () in
      let signature = sign_message wallet_key message in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error (Siwe.Verification Wei_eio.Siwe.Nonce_mismatch) -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "a wrong nonce must fail")

let test_replayed_nonce () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      Hashtbl.replace store.links
        (Wei.Address.to_hex wallet)
        (principal "alice");
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:wallet () in
      let signature = sign_message wallet_key message in
      let text = Wei.Siwe.to_string message in
      (match Siwe.verify siwe ~session ~message:text ~signature with
      | Ok _ -> ()
      | Error error ->
          Alcotest.failf "first verify failed: %a" Siwe.pp_error error);
      match Siwe.verify siwe ~session ~message:text ~signature with
      | Error Siwe.Missing_nonce -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "a replayed nonce must fail")

let test_expired_window () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let message =
        make_message ~nonce ~address:wallet
          ~expiration_time:"2026-01-02T02:04:05Z" ()
      in
      let signature = sign_message wallet_key message in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error (Siwe.Verification Wei_eio.Siwe.Expired_message) -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "an expired message must fail")

let test_mock_eip1271 () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      Hashtbl.replace store.links
        (Wei.Address.to_hex contract_wallet)
        (principal "bob");
      let seen = ref None in
      let client =
        Siwe.Client.of_fun (fun ~address ~digest ~signature:_ ->
            seen := Some (address, digest);
            Ok (Wei.Address.equal address contract_wallet))
      in
      let siwe = create_siwe harness ~client ~accounts:(accounts store) () in
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:contract_wallet () in
      let signature = sign_message wallet_key message in
      (match
         Siwe.verify siwe ~session
           ~message:(Wei.Siwe.to_string message)
           ~signature
       with
      | Ok authenticated ->
          Alcotest.(check string)
            "EIP-1271 account" "bob@example.com" authenticated.email
      | Error error -> Alcotest.failf "verify failed: %a" Siwe.pp_error error);
      match !seen with
      | Some (address, digest) ->
          Alcotest.(check bool)
            "checked the contract address" true
            (Wei.Address.equal address contract_wallet);
          Alcotest.(check bool)
            "checked the SIWE digest" true
            (Wei.Hash.equal digest (Wei.Siwe.hash message))
      | None -> Alcotest.fail "the EIP-1271 client was not called")

let test_eip1271_rejects () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      Hashtbl.replace store.links
        (Wei.Address.to_hex contract_wallet)
        (principal "bob");
      let client =
        Siwe.Client.of_fun (fun ~address:_ ~digest:_ ~signature:_ -> Ok false)
      in
      let siwe = create_siwe harness ~client ~accounts:(accounts store) () in
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:contract_wallet () in
      let signature = sign_message wallet_key message in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error (Siwe.Verification Wei_eio.Siwe.Invalid_signature) -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "an invalid EIP-1271 signature must fail")

let test_link_to_authenticated_account () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let alice = principal "alice" in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      Session.set_principal session (Some alice);
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:other_wallet () in
      let signature = sign_message other_key message in
      (match
         Siwe.verify siwe ~session
           ~message:(Wei.Siwe.to_string message)
           ~signature
       with
      | Ok authenticated ->
          Alcotest.(check string)
            "the authenticated account stays" "alice@example.com"
            authenticated.email
      | Error error -> Alcotest.failf "link failed: %a" Siwe.pp_error error);
      Alcotest.(check int) "one link call" 1 store.link_calls;
      Alcotest.(check bool)
        "wallet persisted" true
        (Hashtbl.mem store.links (Wei.Address.to_hex other_wallet));

      Hashtbl.replace store.links (Wei.Address.to_hex wallet) (principal "bob");
      Session.set_principal session (Some alice);
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:wallet () in
      let signature = sign_message wallet_key message in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error Siwe.Wallet_linked_elsewhere -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "a wallet owned by another account must fail")

let test_unlinked_wallet () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let message = make_message ~nonce ~address:wallet () in
      let signature = sign_message wallet_key message in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error (Siwe.Unlinked_wallet address) ->
          Alcotest.(check bool)
            "unlinked address" true
            (Wei.Address.equal address wallet)
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "an unlinked wallet must not log in")

let test_http_linked_wallet_login () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      Hashtbl.replace store.links
        (Wei.Address.to_hex wallet)
        (principal "alice");
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let seed_route =
        Route.make ~name:"seed" ~group:Route.Group.Api ~meth:Route.Method.GET
          ~access:Route.Auth.Public (Route.Path.s "seed")
      in
      let seed =
        Router.public seed_route (fun (_ : Camavel.Env.t) () request ->
            (match Session_store.Middleware.get_session request with
            | Some session -> Session.put session ~key:"seed" "1"
            | None -> ());
            Response.text Camavel_http.Status.ok "ok")
      in
      let load_principal request =
        match Session_store.Middleware.get_session request with
        | Some session -> Session.principal session
        | None -> None
      in
      let router =
        Router.Api.dispatch ~env:harness.env ~load_principal
          (seed :: Siwe.routes siwe)
      in
      let handler =
        Session_store.Middleware.wrap ~store:harness.env.sessions
          ~clock:(clock harness) ~secure_cookies:false router
      in
      Eio.Switch.run (fun sw ->
          let client = Test_client.make ~sw handler in
          Test_client.assert_status 200 (Test_client.get client "/seed");
          let nonce_response =
            Test_client.post_json client ~with_csrf:true "/siwe/nonce"
              (`Assoc [])
          in
          Test_client.assert_status 200 nonce_response;
          let nonce =
            match Yojson.Safe.from_string nonce_response.body with
            | `Assoc fields -> (
                match List.assoc_opt "nonce" fields with
                | Some (`String nonce) -> nonce
                | _ -> Alcotest.fail "nonce missing from response")
            | _ -> Alcotest.fail "nonce response is not a JSON object"
          in
          let message = make_message ~nonce ~address:wallet () in
          let signature = sign_message wallet_key message in
          let verify_response =
            Test_client.post_json client ~with_csrf:true "/siwe/verify"
              (`Assoc
                 [
                   ("message", `String (Wei.Siwe.to_string message));
                   ("signature", `String signature);
                 ])
          in
          Test_client.assert_status 200 verify_response;
          let html = verify_response.body in
          Alcotest.(check bool)
            "response names the account" true
            (let needle = "alice@example.com" in
             let rec loop index =
               if index + String.length needle > String.length html then false
               else if String.sub html index (String.length needle) = needle
               then true
               else loop (index + 1)
             in
             loop 0)))

let test_csrf_and_rate_limit () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ~nonce_rate_limit:2 ()
      in
      let seed_route =
        Route.make ~name:"seed" ~group:Route.Group.Api ~meth:Route.Method.GET
          ~access:Route.Auth.Public (Route.Path.s "seed")
      in
      let seed =
        Router.public seed_route (fun (_ : Camavel.Env.t) () request ->
            (match Session_store.Middleware.get_session request with
            | Some session -> Session.put session ~key:"seed" "1"
            | None -> ());
            Response.text Camavel_http.Status.ok "ok")
      in
      let router =
        Router.Api.dispatch ~env:harness.env
          ~load_principal:(fun _ -> None)
          (seed :: Siwe.routes siwe)
      in
      let handler =
        Session_store.Middleware.wrap ~store:harness.env.sessions
          ~clock:(clock harness) ~secure_cookies:false router
      in
      Eio.Switch.run (fun sw ->
          let client = Test_client.make ~sw handler in
          Test_client.assert_status 200 (Test_client.get client "/seed");
          let missing_csrf =
            Test_client.post_json client ~with_csrf:false "/siwe/nonce"
              (`Assoc [])
          in
          Alcotest.(check int) "CSRF failure is 419" 419 missing_csrf.status;
          let first =
            Test_client.post_json client ~with_csrf:true "/siwe/nonce"
              (`Assoc [])
          in
          Test_client.assert_status 200 first;
          let second =
            Test_client.post_json client ~with_csrf:true "/siwe/nonce"
              (`Assoc [])
          in
          Alcotest.(check int) "rate limit is 429" 429 second.status))

let test_scheme_verification () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      Hashtbl.replace store.links
        (Wei.Address.to_hex wallet)
        (principal "alice");
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let build_msg ?scheme ~domain ~uri ~nonce () =
        match
          Wei.Siwe.make ?scheme ~domain ~address:wallet ~uri ~chain_id ~nonce
            ~issued_at ()
        with
        | Ok message -> message
        | Error error ->
            Alcotest.failf "invalid SIWE message: %a" Wei.Siwe.pp_error error
      in
      (* http:// scheme on first line against https:// configured URI fails. *)
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let http_msg =
        build_msg ~scheme:"http" ~domain:"app.example.com"
          ~uri:"https://app.example.com/siwe" ~nonce ()
      in
      (match
         Siwe.verify siwe ~session
           ~message:(Wei.Siwe.to_string http_msg)
           ~signature:(sign_message wallet_key http_msg)
       with
      | Error
          (Siwe.Verification
             (Wei_eio.Siwe.Scheme_mismatch
                { expected = "https"; actual = "http" })) ->
          ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ -> Alcotest.fail "http scheme against https URI must be rejected");
      (* Explicit https:// scheme on first line against https:// URI succeeds. *)
      let session = new_session harness in
      let nonce = Siwe.nonce siwe ~session in
      let https_msg =
        build_msg ~scheme:"https" ~domain:"app.example.com"
          ~uri:"https://app.example.com/siwe" ~nonce ()
      in
      (match
         Siwe.verify siwe ~session
           ~message:(Wei.Siwe.to_string https_msg)
           ~signature:(sign_message wallet_key https_msg)
       with
      | Ok _ -> ()
      | Error error ->
          Alcotest.failf "matching https scheme rejected: %a" Siwe.pp_error
            error);
      (* Against an http:// configured URI, omitted scheme defaults to https
         and fails, while explicit http:// succeeds. *)
      let http_siwe =
        Siwe.create
          ~now:(fun () -> Env_mock.now harness)
          ~rate_limiter:harness.Env_mock.env.rate_limiter
          ~client:(failing_client ()) ~accounts:(accounts store)
          ~claim_nonce:(memory_claim_store ()) ~domain:"localhost:3000"
          ~uri:"http://localhost:3000/siwe" ~chain_id:Z.one ()
      in
      let session = new_session harness in
      let nonce = Siwe.nonce http_siwe ~session in
      let omitted_scheme_msg =
        build_msg ~domain:"localhost:3000" ~uri:"http://localhost:3000/siwe"
          ~nonce ()
      in
      (match
         Siwe.verify http_siwe ~session
           ~message:(Wei.Siwe.to_string omitted_scheme_msg)
           ~signature:(sign_message wallet_key omitted_scheme_msg)
       with
      | Error
          (Siwe.Verification
             (Wei_eio.Siwe.Scheme_mismatch
                { expected = "http"; actual = "https" })) ->
          ()
      | Error error -> Alcotest.failf "unexpected error: %a" Siwe.pp_error error
      | Ok _ ->
          Alcotest.fail
            "absent scheme defaults to https and must fail against http URI");
      let session = new_session harness in
      let nonce = Siwe.nonce http_siwe ~session in
      let matching_http_msg =
        build_msg ~scheme:"http" ~domain:"localhost:3000"
          ~uri:"http://localhost:3000/siwe" ~nonce ()
      in
      match
        Siwe.verify http_siwe ~session
          ~message:(Wei.Siwe.to_string matching_http_msg)
          ~signature:(sign_message wallet_key matching_http_msg)
      with
      | Ok _ -> ()
      | Error error ->
          Alcotest.failf "matching http scheme rejected: %a" Siwe.pp_error error)

let test_http_errors_redact_internals () =
  let make_http_client harness siwe =
    let seed_route =
      Route.make ~name:"seed" ~group:Route.Group.Api ~meth:Route.Method.GET
        ~access:Route.Auth.Public (Route.Path.s "seed")
    in
    let seed =
      Router.public seed_route (fun (_ : Camavel.Env.t) () request ->
          (match Session_store.Middleware.get_session request with
          | Some session -> Session.put session ~key:"seed" "1"
          | None -> ());
          Response.text Camavel_http.Status.ok "ok")
    in
    let router =
      Router.Api.dispatch ~env:harness.Env_mock.env
        ~load_principal:(fun _ -> None)
        (seed :: Siwe.routes siwe)
    in
    Session_store.Middleware.wrap ~store:harness.Env_mock.env.sessions
      ~clock:(clock harness) ~secure_cookies:false router
  in
  let fetch_nonce client =
    let nonce_response =
      Test_client.post_json client ~with_csrf:true "/siwe/nonce" (`Assoc [])
    in
    Test_client.assert_status 200 nonce_response;
    match Yojson.Safe.from_string nonce_response.body with
    | `Assoc fields -> (
        match List.assoc_opt "nonce" fields with
        | Some (`String nonce) -> nonce
        | _ -> Alcotest.fail "nonce missing from response")
    | _ -> Alcotest.fail "nonce response is not a JSON object"
  in
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let failing_accounts =
        {
          Siwe.find_principal =
            (fun _ -> Error "postgres password=supersecret-db-token");
          link_wallet =
            (fun ~principal:_ ~address:_ ->
              Error (`Store_error "postgres password=supersecret-db-token"));
        }
      in
      let failing_rpc_client =
        Siwe.Client.of_fun (fun ~address:_ ~digest:_ ~signature:_ ->
            Error
              (Wei.Error.Rpc
                 {
                   code = -32000;
                   message = "internal-rpc-secret-endpoint";
                   data = None;
                 }))
      in
      let siwe =
        create_siwe harness ~client:failing_rpc_client
          ~accounts:failing_accounts ()
      in
      let handler = make_http_client harness siwe in
      Eio.Switch.run (fun sw ->
          let client = Test_client.make ~sw handler in
          Test_client.assert_status 200 (Test_client.get client "/seed");
          (* Non-object JSON must not echo the payload. *)
          let bad_shape =
            Test_client.post_json client ~with_csrf:true "/siwe/verify"
              (`List [ `String "client-secret-payload" ])
          in
          Alcotest.(check int) "non-object body is 400" 400 bad_shape.status;
          Alcotest.(check bool)
            "non-object payload is not echoed" false
            (contains bad_shape.body "client-secret-payload");
          (* Account store failure must not leak internal error details. *)
          let nonce = fetch_nonce client in
          let msg = make_message ~nonce ~address:wallet () in
          let sig_hex = sign_message wallet_key msg in
          let account_err =
            Test_client.post_json client ~with_csrf:true "/siwe/verify"
              (`Assoc
                 [
                   ("message", `String (Wei.Siwe.to_string msg));
                   ("signature", `String sig_hex);
                 ])
          in
          Alcotest.(check int)
            "account store error is 500" 500 account_err.status;
          Alcotest.(check bool)
            "account store secret is redacted" false
            (contains account_err.body "supersecret-db-token");
          (* EIP-1271 RPC failure must not leak internal RPC error details. *)
          let nonce = fetch_nonce client in
          let contract_msg = make_message ~nonce ~address:contract_wallet () in
          let contract_sig = sign_message wallet_key contract_msg in
          let rpc_err =
            Test_client.post_json client ~with_csrf:true "/siwe/verify"
              (`Assoc
                 [
                   ("message", `String (Wei.Siwe.to_string contract_msg));
                   ("signature", `String contract_sig);
                 ])
          in
          Alcotest.(check int) "EIP-1271 RPC error is 503" 503 rpc_err.status;
          Alcotest.(check bool)
            "EIP-1271 RPC detail is redacted" false
            (contains rpc_err.body "internal-rpc-secret-endpoint")));
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store)
          ~claim_nonce:(fun ~nonce:_ ~expires_at_s:_ ->
            Error "redis://admin:redis-secret@10.0.0.5")
          ()
      in
      let handler = make_http_client harness siwe in
      Eio.Switch.run (fun sw ->
          let client = Test_client.make ~sw handler in
          Test_client.assert_status 200 (Test_client.get client "/seed");
          let nonce = fetch_nonce client in
          let msg = make_message ~nonce ~address:wallet () in
          let sig_hex = sign_message wallet_key msg in
          let claim_err =
            Test_client.post_json client ~with_csrf:true "/siwe/verify"
              (`Assoc
                 [
                   ("message", `String (Wei.Siwe.to_string msg));
                   ("signature", `String sig_hex);
                 ])
          in
          Alcotest.(check int) "nonce store error is 500" 500 claim_err.status;
          Alcotest.(check bool)
            "nonce store secret is redacted" false
            (contains claim_err.body "redis-secret")))

let test_deep_json_and_space_validation () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let store = make_store () in
      let claim_nonce = memory_claim_store () in
      (match
         Siwe.create
           ~now:(fun () -> Env_mock.now harness)
           ~rate_limiter:harness.Env_mock.env.rate_limiter
           ~client:(failing_client ()) ~accounts:(accounts store) ~claim_nonce
           ~domain:"app.example.com extra" ~uri:"https://app.example.com/siwe"
           ~chain_id:Z.one ()
       with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail "domain with spaces must be rejected");
      (match
         Siwe.create
           ~now:(fun () -> Env_mock.now harness)
           ~rate_limiter:harness.Env_mock.env.rate_limiter
           ~client:(failing_client ()) ~accounts:(accounts store) ~claim_nonce
           ~domain:"app.example.com" ~uri:"https://app.example.com/a b"
           ~chain_id:Z.one ()
       with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail "uri with spaces must be rejected");
      let siwe =
        create_siwe harness ~client:(failing_client ())
          ~accounts:(accounts store) ()
      in
      let seed_route =
        Route.make ~name:"seed" ~group:Route.Group.Api ~meth:Route.Method.GET
          ~access:Route.Auth.Public (Route.Path.s "seed")
      in
      let seed =
        Router.public seed_route (fun (_ : Camavel.Env.t) () request ->
            (match Session_store.Middleware.get_session request with
            | Some session -> Session.put session ~key:"seed" "1"
            | None -> ());
            Response.text Camavel_http.Status.ok "ok")
      in
      let router =
        Router.Api.dispatch ~env:harness.Env_mock.env
          ~load_principal:(fun _ -> None)
          (seed :: Siwe.routes siwe)
      in
      let handler =
        Session_store.Middleware.wrap ~store:harness.Env_mock.env.sessions
          ~clock:(clock harness) ~secure_cookies:false router
      in
      Eio.Switch.run (fun sw ->
          let client = Test_client.make ~sw handler in
          Test_client.assert_status 200 (Test_client.get client "/seed");
          let deep_body = String.make 50_000 '[' in
          let response =
            Test_client.request client ~with_csrf:true
              ~headers:[ ("content-type", "application/json") ]
              ~body:deep_body Route.Method.POST "/siwe/verify"
          in
          Alcotest.(check int)
            "deeply nested JSON body returns 400" 400 response.status;
          Alcotest.(check bool)
            "deeply nested JSON body returns invalid_body" true
            (contains response.body "invalid_body")))

let () =
  Alcotest.run "wei_camavel_siwe"
    [
      ( "siwe",
        [
          Alcotest.test_case "linked wallet login" `Quick
            test_linked_wallet_login;
          Alcotest.test_case "wrong domain consumes the nonce" `Quick
            test_wrong_domain_consumes_nonce;
          Alcotest.test_case "wrong nonce" `Quick test_wrong_nonce;
          Alcotest.test_case "replayed nonce" `Quick test_replayed_nonce;
          Alcotest.test_case "expired window" `Quick test_expired_window;
          Alcotest.test_case "mock EIP-1271 contract" `Quick test_mock_eip1271;
          Alcotest.test_case "EIP-1271 rejection" `Quick test_eip1271_rejects;
          Alcotest.test_case "link to authenticated account" `Quick
            test_link_to_authenticated_account;
          Alcotest.test_case "unlinked wallet" `Quick test_unlinked_wallet;
          Alcotest.test_case "HTTP linked wallet login" `Quick
            test_http_linked_wallet_login;
          Alcotest.test_case "CSRF and rate limits" `Quick
            test_csrf_and_rate_limit;
          Alcotest.test_case "claim store failure is closed" `Quick
            test_claim_store_failure_fails_closed;
          Alcotest.test_case "cookie store replay" `Quick
            test_replay_cookie_store;
          Alcotest.test_case "memory store replay" `Quick
            test_replay_memory_store;
          Alcotest.test_case "scheme verification" `Quick
            test_scheme_verification;
          Alcotest.test_case "HTTP errors redact internals" `Quick
            test_http_errors_redact_internals;
          Alcotest.test_case "deep JSON and whitespace validation" `Quick
            test_deep_json_and_space_validation;
        ]
        @ Db_harness.dual_dialect_cases ~migrations_dir:"fixtures/siwe_sessions"
            "database store replay" (fun _dialect pool ->
              run_database_replay pool) );
    ]
