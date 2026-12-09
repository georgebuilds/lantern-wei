module Siwe = Wei_camavel.Siwe
module Session = Camavel_http.Session
module Session_store = Camavel_http.Session_store
module Router = Camavel_http.Router
module Route = Camavel_shared.Route
module Response = Camavel_http.Response
module Test_client = Camavel_test.Test_client
module Env_mock = Camavel_test.Env_mock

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

let create_siwe harness ?(nonce_rate_limit = 30) ?(verify_rate_limit = 20)
    ~client ~accounts () =
  Siwe.create
    ~now:(fun () -> Env_mock.now harness)
    ~rate_limiter:harness.Env_mock.env.rate_limiter ~client ~accounts
    ~domain:"app.example.com" ~uri:"https://app.example.com/siwe"
    ~chain_id:Z.one ~nonce_rate_limit ~verify_rate_limit ()

let clock harness =
  (harness.Env_mock.mock_clock :> float Eio.Time.clock_ty Eio.Resource.t)

let new_session harness =
  harness.Env_mock.env.sessions.Session.Store.load_or_create
    ~clock:(clock harness) ~cookie_value:None

let failing_client () =
  Siwe.Client.of_fun (fun ~address:_ ~digest:_ ~signature:_ ->
      Alcotest.fail "the EIP-1271 client must not be called")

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
        ] );
    ]
