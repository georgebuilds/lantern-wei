let u256 value =
  match U256.of_int value with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %d" value

let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let request_field body name =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let request_id body =
  match request_field body "id" with Some id -> id | None -> `Null

let request_method body =
  match request_field body "method" with
  | Some (`String method_) -> method_
  | _ -> Alcotest.fail "the mock received a request without a method"

let request_params body =
  match request_field body "params" with
  | Some (`List params) -> params
  | _ -> []

let result body value =
  `Assoc
    [ ("jsonrpc", `String "2.0"); ("id", request_id body); ("result", value) ]
  |> Yojson.Safe.to_string

let error body code message =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", request_id body);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]
  |> Yojson.Safe.to_string

type state = {
  mutable pending : int;
  mutable pending_reads : int;
  mutable sends : int;
  mutable sent : string list;
  mutable next_error : (int * string) option;
}

let create_state () =
  { pending = 0; pending_reads = 0; sends = 0; sent = []; next_error = None }

let transport state =
  Wei_eio.Transport.of_fun ~name:"mock" (fun body ->
      Ok
        (match request_method body with
        | "eth_chainId" -> result body (`String "0x1")
        | "eth_getTransactionCount" ->
            let value = state.pending in
            state.pending_reads <- state.pending_reads + 1;
            state.pending <- state.pending + 5;
            result body (`String (Printf.sprintf "0x%x" value))
        | "eth_sendRawTransaction" -> (
            state.sends <- state.sends + 1;
            let raw =
              match request_params body with
              | [ `String raw ] -> Hex.decode raw |> Result.get_ok
              | _ -> Alcotest.fail "the raw transaction is missing"
            in
            state.sent <- raw :: state.sent;
            match state.next_error with
            | Some (code, message) ->
                state.next_error <- None;
                error body code message
            | None -> result body (`String (Hash.to_hex (Keccak.hash raw))))
        | method_ -> Alcotest.failf "unexpected method %s" method_))

let signing_key () =
  match
    Signature.secret_key_of_hex
      "0x1234567890123456789012345678901234567890123456789012345678901234"
  with
  | Ok key -> key
  | Error error -> Alcotest.failf "invalid key: %a" Signature.pp_error error

let signer () =
  let key = signing_key () in
  {
    Wei_eio.Wallet.address = Signature.address key;
    sign =
      (fun unsigned ->
        match Transaction.signing_hash unsigned with
        | Ok digest -> Ok (Signature.sign key digest)
        | Error error ->
            Error
              (Wei.Error.Signer
                 (Format.asprintf "%a" Transaction.pp_error error)));
  }

let failing_signer () =
  {
    Wei_eio.Wallet.address = Signature.address (signing_key ());
    sign = (fun _ -> Error (Wei.Error.Signer "test failure"));
  }

let recipient = address ("0x" ^ String.make 40 'b')

let build ~nonce =
  Ok
    (Transaction.Eip1559
       {
         chain_id = U256.one;
         nonce;
         max_priority_fee_per_gas = u256 1;
         max_fee_per_gas = u256 2;
         gas = u256 21000;
         to_ = Some recipient;
         value = U256.zero;
         data = "";
         access_list = [];
       })

let nonce_of_raw raw =
  match Transaction.decode raw with
  | Error error ->
      Alcotest.failf "the sent transaction did not decode: %a"
        Transaction.pp_error error
  | Ok signed -> (
      match Transaction.unsigned signed with
      | Transaction.Eip1559 transaction -> U256.to_string transaction.nonce
      | _ -> Alcotest.fail "expected an EIP-1559 transaction")

let with_wallet state action =
  Eio_mock.Backend.run_full (fun _env ->
      match Wei_eio.Provider.create (transport state) with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider ->
          let wallet = Wei_eio.Wallet.create provider (signer ()) in
          action wallet)

let test_sequential_nonces () =
  let state = create_state () in
  with_wallet state (fun wallet ->
      for _ = 1 to 2 do
        match Wei_eio.Wallet.write_builder wallet ~build with
        | Error error ->
            Alcotest.failf "unexpected error: %a" Wei.Error.pp error
        | Ok (_, hash_) ->
            Alcotest.(check bool)
              "hash" true
              (Hash.equal hash_ (Keccak.hash (List.hd state.sent)))
      done;
      Alcotest.(check int) "sends" 2 state.sends;
      let nonces = List.rev_map nonce_of_raw state.sent in
      Alcotest.(check (list string)) "nonces" [ "0"; "1" ] nonces)

let test_nonce_error_resync () =
  let state = create_state () in
  state.next_error <- Some (-32000, "nonce too low");
  with_wallet state (fun wallet ->
      match Wei_eio.Wallet.write_builder wallet ~build with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ ->
          Alcotest.(check int) "sends" 2 state.sends;
          Alcotest.(check int) "pending reads" 2 state.pending_reads;
          let nonces = List.rev_map nonce_of_raw state.sent in
          Alcotest.(check (list string)) "nonces" [ "0"; "5" ] nonces)

let test_already_known () =
  let state = create_state () in
  state.next_error <- Some (-32000, "already known");
  with_wallet state (fun wallet ->
      (match Wei_eio.Wallet.write_builder wallet ~build with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok (_, hash_) ->
          Alcotest.(check int) "sends" 1 state.sends;
          Alcotest.(check bool)
            "hash" true
            (Hash.equal hash_ (Keccak.hash (List.hd state.sent))));
      match Wei_eio.Wallet.write_builder wallet ~build with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ ->
          Alcotest.(check int) "pending reads" 1 state.pending_reads;
          Alcotest.(check (list string))
            "nonces" [ "0"; "1" ]
            (List.rev_map nonce_of_raw state.sent))

let test_rejected_submission_keeps_nonce () =
  let state = create_state () in
  state.next_error <- Some (-32000, "unknown transaction");
  with_wallet state (fun wallet ->
      (match Wei_eio.Wallet.write_builder wallet ~build with
      | Error
          (Wei.Error.Rpc { code = -32000; message = "unknown transaction"; _ })
        ->
          ()
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ -> Alcotest.fail "the node rejected the transaction");
      Alcotest.(check int) "sends before retry" 1 state.sends;
      match Wei_eio.Wallet.write_builder wallet ~build with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ ->
          Alcotest.(check int) "pending reads" 1 state.pending_reads;
          Alcotest.(check (list string))
            "reused nonce" [ "0"; "0" ]
            (List.rev_map nonce_of_raw state.sent))

let test_signer_failure_keeps_nonce () =
  let state = create_state () in
  Eio_mock.Backend.run_full (fun _env ->
      match Wei_eio.Provider.create (transport state) with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          let nonces = Wei_eio.Nonce.create () in
          let wallet =
            Wei_eio.Wallet.create ~nonces provider (failing_signer ())
          in
          (match Wei_eio.Wallet.write_builder wallet ~build with
          | Error (Wei.Error.Signer "test failure") -> ()
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ -> Alcotest.fail "the signer should fail");
          Alcotest.(check int) "sends" 0 state.sends;
          (match Wei_eio.Nonce.peek nonces (Wei_eio.Wallet.address wallet) with
          | Some nonce ->
              Alcotest.(check string)
                "reserved nonce" "0" (U256.to_string nonce)
          | None -> Alcotest.fail "the nonce should have been read");
          let wallet = Wei_eio.Wallet.create ~nonces provider (signer ()) in
          match Wei_eio.Wallet.write_builder wallet ~build with
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ ->
              let nonces = List.rev_map nonce_of_raw state.sent in
              Alcotest.(check (list string)) "reused nonce" [ "0" ] nonces))

let test_concurrent_nonces () =
  let state = create_state () in
  Eio_mock.Backend.run_full (fun env ->
      match Wei_eio.Provider.create (transport state) with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider ->
          let nonces = Wei_eio.Nonce.create () in
          let results = ref [] in
          let one () =
            match
              Wei_eio.Nonce.with_nonce nonces provider recipient (fun ~nonce ->
                  Eio.Time.sleep env#clock 0.01;
                  Ok (U256.to_string nonce))
            with
            | Ok nonce -> results := nonce :: !results
            | Error error ->
                Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          in
          Eio.Fiber.both one one;
          Alcotest.(check (list string))
            "nonces" [ "0"; "1" ]
            (List.sort String.compare !results))

let test_callback_exception_does_not_poison_nonce () =
  let state = create_state () in
  Eio_mock.Backend.run_full (fun _env ->
      match Wei_eio.Provider.create (transport state) with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          let nonces = Wei_eio.Nonce.create () in
          let wallet = Wei_eio.Wallet.create ~nonces provider (signer ()) in
          (match
             Wei_eio.Wallet.write_builder wallet ~build:(fun ~nonce:_ ->
                 failwith "builder raised")
           with
          | _ -> Alcotest.fail "expected the raising builder to propagate"
          | exception Failure message ->
              Alcotest.(check string)
                "builder exception" "builder raised" message);
          let raising_signer =
            {
              Wei_eio.Wallet.address = Wei_eio.Wallet.address wallet;
              sign = (fun _ -> failwith "signer raised");
            }
          in
          let bad_wallet =
            Wei_eio.Wallet.create ~nonces provider raising_signer
          in
          (match Wei_eio.Wallet.write_builder bad_wallet ~build with
          | _ -> Alcotest.fail "expected the raising signer to propagate"
          | exception Failure message ->
              Alcotest.(check string) "signer exception" "signer raised" message);
          Alcotest.(check int) "no sends after failures" 0 state.sends;
          (match Wei_eio.Nonce.peek nonces (Wei_eio.Wallet.address wallet) with
          | Some nonce ->
              Alcotest.(check string)
                "unconsumed nonce retained" "0" (U256.to_string nonce)
          | None -> Alcotest.fail "expected the fetched nonce to be retained");
          match Wei_eio.Wallet.write_builder wallet ~build with
          | Error error ->
              Alcotest.failf "follow-up write failed: %a" Wei.Error.pp error
          | Ok _ ->
              Alcotest.(check int) "sends" 1 state.sends;
              Alcotest.(check (list string))
                "reused unconsumed nonce" [ "0" ]
                (List.rev_map nonce_of_raw state.sent)))

let test_eip7702_wallet_preflight () =
  let state = create_state () in
  let key = signing_key () in
  let sign_calls = ref 0 in
  let tracked_signer =
    let base = signer () in
    {
      base with
      sign =
        (fun unsigned ->
          incr sign_calls;
          base.sign unsigned);
    }
  in
  let make_auth chain =
    Transaction.sign_authorization ~secret_key:key ~chain_id:chain
      ~address:recipient ~nonce:U256.zero
    |> Result.get_ok
  in
  let build_7702 ~tx_chain ~auths ~nonce =
    Ok
      (Transaction.Eip7702
         {
           chain_id = tx_chain;
           nonce;
           max_priority_fee_per_gas = u256 1;
           max_fee_per_gas = u256 2;
           gas = u256 50000;
           to_ = recipient;
           value = U256.zero;
           data = "";
           access_list = [];
           authorization_list = auths;
         })
  in
  Eio_mock.Backend.run_full (fun _env ->
      match Wei_eio.Provider.create (transport state) with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          let wallet = Wei_eio.Wallet.create provider tracked_signer in
          (* Mismatched authorization chain id fails before invoking signer. *)
          (match
             Wei_eio.Wallet.write_builder wallet
               ~build:
                 (build_7702 ~tx_chain:U256.one ~auths:[ make_auth (u256 10) ])
           with
          | Error (Wei.Error.Signer _) -> ()
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ -> Alcotest.fail "wrong-chain authorization was submitted");
          (* Transaction chain id mismatch with provider also fails preflight. *)
          (match
             Wei_eio.Wallet.write_builder wallet
               ~build:
                 (build_7702 ~tx_chain:(u256 10) ~auths:[ make_auth (u256 10) ])
           with
          | Error (Wei.Error.Signer _) -> ()
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ -> Alcotest.fail "wrong-chain transaction was submitted");
          Alcotest.(check int)
            "signer not called on preflight failures" 0 !sign_calls;
          Alcotest.(check int) "no RPC sends" 0 state.sends;
          (* Matching and chain-zero authorizations succeed with nonce 0. *)
          match
            Wei_eio.Wallet.write_builder wallet
              ~build:
                (build_7702 ~tx_chain:U256.one
                   ~auths:[ make_auth U256.one; make_auth U256.zero ])
          with
          | Error error ->
              Alcotest.failf "valid EIP-7702 write failed: %a" Wei.Error.pp
                error
          | Ok (signed, _) -> (
              Alcotest.(check int) "signer called once" 1 !sign_calls;
              Alcotest.(check int) "sent once" 1 state.sends;
              match Transaction.unsigned signed with
              | Transaction.Eip7702 tx ->
                  Alcotest.(check string)
                    "reused nonce 0" "0" (U256.to_string tx.nonce)
              | _ -> Alcotest.fail "expected EIP-7702 transaction")))

let test_nonce_cancellation_unblocks_and_clears_cache () =
  let state = create_state () in
  Eio_mock.Backend.run_full (fun _env ->
      match Wei_eio.Provider.create (transport state) with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          let nonces = Wei_eio.Nonce.create () in
          let addr = (signer ()).address in
          let started = Eio.Promise.create () in
          let outcome =
            Eio.Fiber.first
              (fun () ->
                let _ =
                  Wei_eio.Nonce.with_nonce nonces provider addr (fun ~nonce:_ ->
                      Eio.Promise.resolve (snd started) ();
                      Eio.Fiber.await_cancel ())
                in
                `Completed)
              (fun () ->
                Eio.Promise.await (fst started);
                `Cancelled)
          in
          (match outcome with
          | `Cancelled -> ()
          | `Completed -> Alcotest.fail "stalled with_nonce ignored cancel");
          Alcotest.(check bool)
            "cancelled with_nonce clears cached nonce" true
            (Option.is_none (Wei_eio.Nonce.peek nonces addr));
          let wallet = Wei_eio.Wallet.create ~nonces provider (signer ()) in
          match Wei_eio.Wallet.write_builder wallet ~build with
          | Ok _ -> Alcotest.(check int) "follow-up send succeeds" 1 state.sends
          | Error error ->
              Alcotest.failf "follow-up write after cancel failed: %a"
                Wei.Error.pp error))

let tests =
  [
    Alcotest.test_case "sequential nonces" `Quick test_sequential_nonces;
    Alcotest.test_case "nonce error resync" `Quick test_nonce_error_resync;
    Alcotest.test_case "already known" `Quick test_already_known;
    Alcotest.test_case "rejected submission keeps nonce" `Quick
      test_rejected_submission_keeps_nonce;
    Alcotest.test_case "signer failure" `Quick test_signer_failure_keeps_nonce;
    Alcotest.test_case "concurrent nonces" `Quick test_concurrent_nonces;
    Alcotest.test_case "callback exception keeps lock usable" `Quick
      test_callback_exception_does_not_poison_nonce;
    Alcotest.test_case "EIP-7702 preflight" `Quick test_eip7702_wallet_preflight;
    Alcotest.test_case "nonce cancellation unblocks and clears cache" `Quick
      test_nonce_cancellation_unblocks_and_clears_cache;
  ]

let () = Alcotest.run "wei_eio_wallet" [ ("wallet", tests) ]
