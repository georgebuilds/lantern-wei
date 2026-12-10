module Siwe = Wei_camavel.Siwe
module Indexer = Wei_camavel.Indexer
module Session = Camavel_http.Session
module Env_mock = Camavel_test.Env_mock
module Db_harness = Camavel_test.Db_harness
module Fake_chain = Wei_camavel_test_support.Fake_chain
module Transfer = Wei_camavel_test_support.Transfer
module Ledger = Wei_camavel_test_support.Ledger

let key =
  match
    Wei.Signature.secret_key_of_hex
      "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"
  with
  | Ok key -> key
  | Error error -> Alcotest.failf "key: %a" Wei.Signature.pp_error error

let wallet = Wei.Signature.address key

let user_id =
  match Camavel_shared.Id.User_id.of_string "sample-user" with
  | Ok id -> id
  | Error message -> Alcotest.fail message

let principal =
  {
    Session.Principal.user_id;
    email = "sample@example.com";
    email_verified_at = Some "2026-01-01T00:00:00Z";
  }

let fixed_now =
  match Ptime.of_rfc3339 "2026-01-02T03:04:05Z" with
  | Ok (time, _, _) -> Ptime.to_float_s time
  | Error _ -> failwith "invalid time"

let chain_id =
  match Wei.U256.of_int 1 with
  | Ok value -> value
  | Error _ -> failwith "invalid chain id"

let accounts () =
  {
    Siwe.find_principal =
      (fun address ->
        if Wei.Address.equal address wallet then Ok (Some principal)
        else Ok None);
    link_wallet = (fun ~principal:_ ~address:_ -> Ok ());
  }

let login_with_linked_wallet () =
  Env_mock.with_mock_env ~initial_time:fixed_now (fun harness ->
      let clock =
        (harness.Env_mock.mock_clock :> float Eio.Time.clock_ty Eio.Resource.t)
      in
      let siwe =
        Siwe.create
          ~now:(fun () -> Env_mock.now harness)
          ~rate_limiter:harness.env.rate_limiter
          ~client:
            (Siwe.Client.of_fun (fun ~address:_ ~digest:_ ~signature:_ ->
                 Alcotest.fail "an EOA login must not use EIP-1271"))
          ~accounts:(accounts ())
          ~claim_nonce:
            (let claimed = Hashtbl.create 1 in
             fun ~nonce ~expires_at_s:_ ->
               if Hashtbl.mem claimed nonce then Ok false
               else (
                 Hashtbl.add claimed nonce ();
                 Ok true))
          ~domain:"app.example.com" ~uri:"https://app.example.com/siwe"
          ~chain_id:Z.one ()
      in
      let session =
        harness.env.sessions.Session.Store.load_or_create ~clock
          ~cookie_value:None
      in
      let nonce = Siwe.nonce siwe ~session in
      let message =
        match
          Wei.Siwe.make ~domain:"app.example.com" ~address:wallet
            ~uri:"https://app.example.com/siwe" ~chain_id ~nonce
            ~issued_at:"2026-01-02T03:04:05Z" ()
        with
        | Ok message -> message
        | Error error -> Alcotest.failf "message: %a" Wei.Siwe.pp_error error
      in
      let signature =
        Wei.Siwe.sign key message |> Wei.Signature.to_bytes |> Wei.Hex.encode
      in
      match
        Siwe.verify siwe ~session
          ~message:(Wei.Siwe.to_string message)
          ~signature
      with
      | Error error -> Alcotest.failf "login: %a" Siwe.pp_error error
      | Ok authenticated ->
          Alcotest.(check string)
            "sample application principal" "sample@example.com"
            authenticated.email)

let token = Wei.Contract.at (Fake_chain.address 999)
let u256 value = Wei.U256.of_int value |> Result.get_ok

let transfer from to_ value =
  (Fake_chain.address from, Fake_chain.address to_, u256 value)

let entries =
  [
    (1L, 101, [ transfer 1 2 10 ]);
    (2L, 102, [ transfer 2 3 20 ]);
    (3L, 103, [ transfer 3 4 30 ]);
  ]

let migrations_dir =
  match
    List.find_opt Sys.file_exists
      [ "../migrations"; "migrations"; "overlays/wei_camavel/migrations" ]
  with
  | Some path -> path
  | None -> Alcotest.fail "the overlay migrations directory is missing"

let make_indexer chain ledger =
  let provider =
    match Wei_eio.Provider.create (Fake_chain.transport chain) with
    | Ok provider -> provider
    | Error error -> Alcotest.failf "provider: %a" Wei.Error.pp error
  in
  Indexer.make ~name:"sample-transfers" ~provider ~contract:token
    ~event:(module Transfer)
    ~on_event:(Ledger.on_event ledger) ~on_revert:(Ledger.on_revert ledger)
    ~finality:`Latest ~range:100 ()

let run indexer pool =
  match Indexer.run indexer pool with
  | Ok () -> ()
  | Error message -> Alcotest.failf "indexer: %s" message

let indexer_lifecycle () =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:3L entries;
  let ledger = Ledger.create () in
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      let indexer = make_indexer chain ledger in
      run indexer pool;
      Alcotest.(check int) "sample events" 3 (Ledger.applied_count ledger);
      run indexer pool;
      let restarted = make_indexer chain ledger in
      run restarted pool;
      Alcotest.(check int)
        "restart does not duplicate" 3
        (Ledger.total_applications ledger);
      Ledger.clear_reverts ledger;
      Fake_chain.set_chain chain ~finalized:3L
        [
          (1L, 101, [ transfer 1 2 10 ]);
          (2L, 102, [ transfer 2 3 20 ]);
          (3L, 203, [ transfer 7 8 70 ]);
        ];
      run restarted pool;
      Alcotest.(check (list int64))
        "reorg reverted" [ 3L ]
        (Ledger.reverted_blocks ledger);
      Alcotest.(check int)
        "reorg left one event per block" 3
        (Ledger.total_applications ledger))

let () =
  Alcotest.run "wei_camavel_sample_app"
    [
      ( "sample",
        [
          Alcotest.test_case "linked wallet login" `Quick
            login_with_linked_wallet;
          Alcotest.test_case "indexer restart and reorg" `Quick
            indexer_lifecycle;
        ] );
    ]
