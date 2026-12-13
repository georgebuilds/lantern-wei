let read_file name =
  let path = Filename.concat "fixtures/rpc" name in
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () ->
      let length = in_channel_length channel in
      really_input_string channel length)

let json name = Yojson.Safe.from_string (read_file name)

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let check_json message expected actual =
  Alcotest.(check string)
    message
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string actual)

let test_tag_roundtrip () =
  List.iter
    (fun (tag, text) ->
      Alcotest.(check string) "encode" text (Block.encode_tag tag);
      match Block.decode_tag text with
      | Ok decoded ->
          Alcotest.(check bool) "roundtrip" true (Block.equal_tag tag decoded)
      | Error reason -> Alcotest.failf "decode %s: %s" text reason)
    [
      (Block.Earliest, "earliest");
      (Block.Latest, "latest");
      (Block.Pending, "pending");
      (Block.Safe, "safe");
      (Block.Finalized, "finalized");
      (Block.Number Z.zero, "0x0");
      (Block.Number (Z.of_int 16), "0x10");
    ];
  (match Block.decode_tag "0x00" with
  | Ok _ -> Alcotest.fail "leading zero quantity should be rejected"
  | Error _ -> ());
  match Block.decode_tag "tomorrow" with
  | Ok _ -> Alcotest.fail "an unknown tag should be rejected"
  | Error _ -> ()

let test_block_fixture () =
  match Block.of_json (json "block.json") with
  | Error reason -> Alcotest.failf "block fixture: %s" reason
  | Ok block -> (
      Alcotest.(check string)
        "number" "0x134fd86"
        (Hex.encode_quantity block.header.number);
      Alcotest.(check int)
        "transaction hashes" 2
        (List.length block.transaction_hashes);
      Alcotest.(check string)
        "parent hash"
        ("0x" ^ String.concat "" (List.init 32 (fun _ -> "1b")))
        (Hash.to_hex block.header.parent_hash);
      Alcotest.(check int)
        "bloom bytes" 256
        (String.length block.header.logs_bloom);
      (match Block.of_json (Block.to_json block) with
      | Ok decoded ->
          Alcotest.(check bool) "roundtrip" true (Block.equal block decoded)
      | Error reason -> Alcotest.failf "block roundtrip: %s" reason);
      match
        Block.of_json (`Assoc [ ("transactions", `List [ `Assoc [] ]) ])
      with
      | Ok _ -> Alcotest.fail "full transaction objects should be rejected"
      | Error _ -> ())

let test_receipt_fixture () =
  match Receipt.of_json (json "receipt.json") with
  | Error reason -> Alcotest.failf "receipt fixture: %s" reason
  | Ok receipt -> (
      Alcotest.(check bool) "success" true (Receipt.succeeded receipt);
      Alcotest.(check int) "logs" 1 (List.length receipt.logs);
      Alcotest.(check string)
        "gas used" "0x5208"
        (Hex.encode_quantity receipt.gas_used);
      match Receipt.of_json (Receipt.to_json receipt) with
      | Ok decoded ->
          Alcotest.(check bool) "roundtrip" true (Receipt.equal receipt decoded)
      | Error reason -> Alcotest.failf "receipt roundtrip: %s" reason)

let test_log_fixture () =
  match json "logs.json" with
  | `List values ->
      let logs =
        List.map
          (fun value ->
            match Log.of_json value with
            | Ok log -> log
            | Error reason -> Alcotest.failf "log fixture: %s" reason)
          values
      in
      Alcotest.(check int) "logs" 2 (List.length logs);
      let first = List.hd logs in
      Alcotest.(check int) "topics" 1 (List.length first.topics);
      Alcotest.(check int) "data bytes" 0 (String.length first.data);
      let second = List.nth logs 1 in
      Alcotest.(check bool) "removed" true second.removed;
      Alcotest.(check string) "data" "0x1234" (Hex.encode second.data)
  | _ -> Alcotest.fail "logs fixture must be an array"

let test_fee_history_fixture () =
  match Rpc.Fee_history.of_json (json "fee_history.json") with
  | Error reason -> Alcotest.failf "fee history fixture: %s" reason
  | Ok history -> (
      Alcotest.(check int) "base fees" 3 (List.length history.base_fee_per_gas);
      Alcotest.(check int) "ratios" 3 (List.length history.gas_used_ratio);
      Alcotest.(check (option int))
        "reward groups" (Some 2)
        (Option.map List.length history.reward);
      match Rpc.Fee_history.of_json (Rpc.Fee_history.to_json history) with
      | Ok decoded ->
          Alcotest.(check bool)
            "roundtrip" true
            (Rpc.Fee_history.equal history decoded)
      | Error reason -> Alcotest.failf "fee history roundtrip: %s" reason)

let test_transaction_fixture () =
  match Rpc.Transaction.of_json (json "transaction.json") with
  | Error reason -> Alcotest.failf "transaction fixture: %s" reason
  | Ok transaction -> (
      Alcotest.(check string)
        "hash"
        ("0x" ^ String.concat "" (List.init 32 (fun _ -> "3a")))
        (Hash.to_hex transaction.hash);
      Alcotest.(check string)
        "nonce" "0x7"
        (Hex.encode_quantity transaction.nonce);
      Alcotest.(check int) "access list" 1 (List.length transaction.access_list);
      Alcotest.(check bool)
        "chain id" true
        (Option.equal Z.equal transaction.chain_id (Some Z.one));
      match Rpc.Transaction.of_json (Rpc.Transaction.to_json transaction) with
      | Ok decoded ->
          Alcotest.(check bool)
            "roundtrip" true
            (Rpc.Transaction.equal transaction decoded)
      | Error reason -> Alcotest.failf "transaction roundtrip: %s" reason)

let test_request_encoding () =
  let owner = address "0x4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a" in
  let contract = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let call =
    Rpc.Call.make
      ~to_:(address "0x4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b")
      ~data:(Hex.decode "0xa9059cbb" |> Result.get_ok)
      ()
  in
  let module Packed = struct
    type t = Pack : 'a Rpc.request * Yojson.Safe.t -> t
  end in
  let open Packed in
  let request id method_ params =
    `Assoc
      [
        ("jsonrpc", `String "2.0");
        ("id", `Int id);
        ("method", `String method_);
        ("params", `List params);
      ]
  in
  let cases : t list =
    [
      Pack (Rpc.Chain_id, request 1 "eth_chainId" []);
      Pack (Rpc.Block_number, request 1 "eth_blockNumber" []);
      Pack
        ( Rpc.Balance { address = owner; block = Block.Latest },
          request 1 "eth_getBalance"
            [
              `String "0x4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a";
              `String "latest";
            ] );
      Pack
        ( Rpc.Nonce { address = owner; block = Block.Number (Z.of_int 16) },
          request 1 "eth_getTransactionCount"
            [
              `String "0x4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a";
              `String "0x10";
            ] );
      Pack (Rpc.Gas_price, request 1 "eth_gasPrice" []);
      Pack
        ( Rpc.Fee_history
            {
              block_count = Z.of_int 2;
              newest_block = Block.Latest;
              reward_percentiles = [ 25.0; 75.0 ];
            },
          request 1 "eth_feeHistory"
            [
              `String "0x2";
              `String "latest";
              `List [ `Float 25.0; `Float 75.0 ];
            ] );
      Pack
        ( Rpc.Call { call; block = Block.Latest },
          request 1 "eth_call"
            [
              `Assoc
                [
                  ("to", `String "0x4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b");
                  ("data", `String "0xa9059cbb");
                ];
              `String "latest";
            ] );
      Pack
        ( Rpc.Estimate_gas { call; block = None },
          request 1 "eth_estimateGas"
            [
              `Assoc
                [
                  ("to", `String "0x4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b");
                  ("data", `String "0xa9059cbb");
                ];
            ] );
      Pack
        ( Rpc.Send_raw_transaction "\x02\x01",
          request 1 "eth_sendRawTransaction" [ `String "0x0201" ] );
      Pack
        ( Rpc.Transaction_by_hash (hash ("0x" ^ String.make 64 'a')),
          request 1 "eth_getTransactionByHash"
            [ `String ("0x" ^ String.make 64 'a') ] );
      Pack
        ( Rpc.Receipt_by_hash (hash ("0x" ^ String.make 64 'a')),
          request 1 "eth_getTransactionReceipt"
            [ `String ("0x" ^ String.make 64 'a') ] );
      Pack (Rpc.Logs (Log.filter ()), request 1 "eth_getLogs" [ `Assoc [] ]);
      Pack
        ( Rpc.Subscribe Subscription.New_heads,
          request 1 "eth_subscribe" [ `String "newHeads" ] );
      Pack
        ( Rpc.Subscribe (Subscription.Logs (Log.filter ~address:[ contract ] ())),
          request 1 "eth_subscribe"
            [
              `String "logs";
              `Assoc
                [
                  ( "address",
                    `List
                      [ `String "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" ]
                  );
                ];
            ] );
      Pack
        ( Rpc.Unsubscribe "0xabc",
          request 1 "eth_unsubscribe" [ `String "0xabc" ] );
      Pack
        ( Rpc.Block_by_number { number = Block.Number (Z.of_int 16) },
          request 1 "eth_getBlockByNumber" [ `String "0x10"; `Bool false ] );
      Pack
        ( Rpc.Block_by_hash { hash = hash ("0x" ^ String.make 64 'b') },
          request 1 "eth_getBlockByHash"
            [ `String ("0x" ^ String.make 64 'b'); `Bool false ] );
    ]
  in
  List.iter
    (fun (Pack (request, expected)) ->
      check_json (Rpc.method_ request) expected (Rpc.encode ~id:1 request))
    cases

let test_filter_encoding () =
  let contract = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let topic = hash ("0x" ^ String.make 64 'c') in
  let filter =
    Log.filter
      ~from_block:(Block.Number (Z.of_int 4))
      ~to_block:Block.Latest ~address:[ contract ]
      ~topics:[ Log.One topic; Log.Any ] ()
  in
  check_json "filter"
    (`Assoc
       [
         ("fromBlock", `String "0x4");
         ("toBlock", `String "latest");
         ( "address",
           `List [ `String "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" ] );
         ("topics", `List [ `String ("0x" ^ String.make 64 'c'); `Null ]);
       ])
    (Log.filter_to_json filter);
  match Log.decode_topic (`List [ `String ("0x" ^ String.make 64 'c') ]) with
  | Ok (Log.Any_of [ topic_hash ]) ->
      Alcotest.(check bool)
        "topic hash" true
        (Hash.equal topic_hash (hash ("0x" ^ String.make 64 'c')))
  | Ok _ -> Alcotest.fail "expected a one-element OR set"
  | Error reason -> Alcotest.failf "decode topic: %s" reason

let test_decode_response () =
  let block = json "block.json" in
  let response =
    `Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 7); ("result", block) ]
  in
  (match
     Rpc.decode_response ~id:7
       (Rpc.Block_by_number { number = Block.Latest })
       response
   with
  | Error error -> Alcotest.failf "decode response: %a" Error.pp error
  | Ok (Some decoded) ->
      Alcotest.(check int)
        "transactions" 2
        (List.length decoded.transaction_hashes)
  | Ok None -> Alcotest.fail "expected a block");
  (match
     Rpc.decode_response ~id:8
       (Rpc.Block_by_number { number = Block.Latest })
       response
   with
  | Error (Error.Decode _) -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" Error.pp error
  | Ok _ -> Alcotest.fail "a mismatched id should fail");
  let call =
    Rpc.Call.make ~to_:(address "0x4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b") ()
  in
  match
    Rpc.decode_response ~id:1
      (Rpc.Call { call; block = Block.Latest })
      (json "error_revert.json")
  with
  | Error (Error.Reverted (Error.Custom { selector; _ })) ->
      Alcotest.(check string) "selector" "0xdeadbeef" (Hex.encode selector)
  | Error error -> Alcotest.failf "unexpected error: %a" Error.pp error
  | Ok _ -> Alcotest.fail "a revert should fail"

let test_at_block () =
  let owner = address "0x4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a" in
  match
    Rpc.at_block Block.Finalized
      (Rpc.Balance { address = owner; block = Block.Latest })
  with
  | Rpc.Balance { block = Block.Finalized; _ } -> ()
  | _ -> Alcotest.fail "at_block did not replace the tag"

let test_receipt_without_status () =
  let without_status =
    match json "receipt.json" with
    | `Assoc fields ->
        `Assoc (List.filter (fun (name, _) -> name <> "status") fields)
    | _ -> Alcotest.fail "the receipt fixture is not an object"
  in
  match Receipt.of_json without_status with
  | Error reason -> Alcotest.failf "receipt without status: %s" reason
  | Ok receipt -> (
      (match receipt.Receipt.status with
      | Receipt.Unknown value when Z.equal value Z.zero -> ()
      | _ -> Alcotest.fail "a missing status should be Unknown 0");
      let encoded = Receipt.to_json receipt in
      (match encoded with
      | `Assoc fields ->
          Alcotest.(check bool)
            "status omitted" false
            (List.mem_assoc "status" fields)
      | _ -> Alcotest.fail "the encoded receipt is not an object");
      match Receipt.of_json encoded with
      | Ok decoded ->
          Alcotest.(check bool) "roundtrip" true (Receipt.equal receipt decoded)
      | Error reason -> Alcotest.failf "receipt roundtrip: %s" reason)

let test_high_s_authorization () =
  let order =
    Z.of_string
      "0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141"
  in
  let high_s = "0x" ^ Z.format "%x" (Z.sub order Z.one) in
  let json =
    Printf.sprintf
      {|{"hash":"0x%s","nonce":"0x0","from":"0x%s","value":"0x0","gas":"0x5208","input":"0x","type":"0x4","chainId":"0x1","authorizationList":[{"chainId":"0x1","address":"0x%s","nonce":"0x0","yParity":"0x0","r":"0x1","s":"%s"}]}|}
      (String.make 64 'a') (String.make 40 'c') (String.make 40 'e') high_s
  in
  match Rpc.Transaction.of_json (Yojson.Safe.from_string json) with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "a high-s authorization was accepted"

let test_subscription_codecs () =
  let response =
    `Assoc
      [
        ("jsonrpc", `String "2.0"); ("id", `Int 1); ("result", `String "0xabc");
      ]
  in
  (match
     Rpc.decode_response ~id:1 (Rpc.Subscribe Subscription.New_heads) response
   with
  | Ok "0xabc" -> ()
  | Ok _ -> Alcotest.fail "the subscription id was not decoded"
  | Error error -> Alcotest.failf "subscribe response: %a" Error.pp error);
  (match
     Rpc.decode_response ~id:1 (Rpc.Subscribe Subscription.New_heads)
       (`Assoc
          [
            ("jsonrpc", `String "2.0");
            ("id", `Int 1);
            ("result", `String "not-hex");
          ])
   with
  | Error (Error.Decode _) -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" Error.pp error
  | Ok _ -> Alcotest.fail "a non-hex subscription id was accepted");
  match
    Rpc.decode_response ~id:2 (Rpc.Unsubscribe "0xabc")
      (`Assoc
         [ ("jsonrpc", `String "2.0"); ("id", `Int 2); ("result", `Bool true) ])
  with
  | Ok true -> ()
  | Ok false -> Alcotest.fail "a true unsubscribe response decoded as false"
  | Error error -> Alcotest.failf "unsubscribe response: %a" Error.pp error

let test_subscription_notification () =
  let header_notification =
    `Assoc
      [
        ("jsonrpc", `String "2.0");
        ("method", `String "eth_subscription");
        ( "params",
          `Assoc
            [ ("subscription", `String "0xabc"); ("result", json "block.json") ]
        );
      ]
  in
  (match
     Subscription.notification_of_json Subscription.New_heads
       header_notification
   with
  | Ok { subscription = "0xabc"; event = Subscription.Header header } ->
      Alcotest.(check string)
        "header number" "0x134fd86"
        (Hex.encode_quantity header.Block.number)
  | Ok _ -> Alcotest.fail "the newHeads notification was not decoded"
  | Error reason -> Alcotest.failf "newHeads notification: %s" reason);
  let log =
    match json "logs.json" with
    | `List (log :: _) -> log
    | _ -> Alcotest.fail "the log fixture is not a non-empty array"
  in
  let log_notification =
    `Assoc
      [
        ("jsonrpc", `String "2.0");
        ("method", `String "eth_subscription");
        ("params", `Assoc [ ("subscription", `String "0xdef"); ("result", log) ]);
      ]
  in
  match
    Subscription.notification_of_json
      (Subscription.Logs (Log.filter ()))
      log_notification
  with
  | Ok { subscription = "0xdef"; event = Subscription.Log decoded } -> (
      match Log.of_json log with
      | Ok expected ->
          Alcotest.(check bool) "log" true (Log.equal expected decoded)
      | Error reason -> Alcotest.failf "log fixture: %s" reason)
  | Ok _ -> Alcotest.fail "the logs notification was not decoded"
  | Error reason -> Alcotest.failf "logs notification: %s" reason

let test_subscription_params () =
  let contract = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let topic = hash ("0x" ^ String.make 64 'c') in
  let filter =
    Log.filter
      ~from_block:(Block.Number (Z.of_int 4))
      ~to_block:Block.Latest ~address:[ contract ] ~topics:[ Log.One topic ] ()
  in
  match Subscription.params (Subscription.Logs filter) with
  | [ `String "logs"; `Assoc fields ] ->
      Alcotest.(check bool)
        "fromBlock is dropped" false
        (List.mem_assoc "fromBlock" fields);
      Alcotest.(check bool)
        "toBlock is dropped" false
        (List.mem_assoc "toBlock" fields);
      Alcotest.(check bool)
        "address kept" true
        (List.mem_assoc "address" fields);
      Alcotest.(check bool) "topics kept" true (List.mem_assoc "topics" fields)
  | _ -> Alcotest.fail "the logs subscription parameters are malformed"

let state_hash_text = "0x00" ^ String.make 62 'a'
let state_hash = hash state_hash_text
let state_block = Rpc.State_block.by_hash state_hash
let state_call = Rpc.Call.make ~to_:Address.zero ~data:"\x00\xab" ()
let zero_address = `String ("0x" ^ String.make 40 '0')

let check_state_wire query method_ args =
  let pin ?require_canonical flags =
    ( Rpc.State_block.by_hash ?require_canonical state_hash,
      `Assoc (("blockHash", `String state_hash_text) :: flags) )
  in
  let tag (tag, expected) = (Rpc.State_block.Tag tag, `String expected) in
  let selectors =
    [
      pin [];
      pin ~require_canonical:false [ ("requireCanonical", `Bool false) ];
      pin ~require_canonical:true [ ("requireCanonical", `Bool true) ];
    ]
    @ List.map tag
        [
          (Block.Earliest, "earliest");
          (Block.Latest, "latest");
          (Block.Pending, "pending");
          (Block.Safe, "safe");
          (Block.Finalized, "finalized");
          (Block.Number Z.zero, "0x0");
          (Block.Number (Z.of_int 16), "0x10");
        ]
  in
  List.iter
    (fun (block, selector) ->
      check_json method_
        (`Assoc
           [
             ("jsonrpc", `String "2.0");
             ("id", `Int 7);
             ("method", `String method_);
             ("params", `List (args @ [ selector ]));
           ])
        (Rpc.encode_state ~id:7 ~block query))
    selectors

let test_state_wire () =
  check_state_wire (Rpc.Read_call state_call) "eth_call"
    [ `Assoc [ ("to", zero_address); ("data", `String "0x00ab") ] ];
  check_state_wire (Rpc.Read_balance Address.zero) "eth_getBalance"
    [ zero_address ];
  check_state_wire (Rpc.Read_nonce Address.zero) "eth_getTransactionCount"
    [ zero_address ];
  check_state_wire (Rpc.Read_code Address.zero) "eth_getCode" [ zero_address ];
  Alcotest.(check bool)
    "short hash rejected" true
    (Result.is_error (Hash.of_hex "0x00"))

let decode_state query result =
  Rpc.decode_state_response ~id:7 ~block:state_block query
    (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 7); ("result", result) ])

let expect_state_decode query result =
  match decode_state query result with
  | Error (Error.Decode _) -> ()
  | Error error -> Alcotest.failf "expected decode error: %a" Error.pp error
  | Ok _ -> Alcotest.failf "accepted %s" (Yojson.Safe.to_string result)

let test_state_results () =
  let data query =
    List.iter
      (fun (input, bytes) ->
        Alcotest.(check string)
          input bytes
          (Result.get_ok (decode_state query (`String input))))
      [ ("0x", ""); ("0x00", "\x00"); ("0x0001", "\x00\x01") ];
    List.iter
      (expect_state_decode query)
      [ `String "0x1"; `String "0001"; `String "0xzz"; `Null ]
  in
  data (Rpc.Read_call state_call);
  data (Rpc.Read_code Address.zero);
  let balance = Rpc.Read_balance Address.zero
  and nonce = Rpc.Read_nonce Address.zero in
  List.iter
    (fun (text, value) ->
      Alcotest.(check string)
        text value
        (U256.to_string (Result.get_ok (decode_state balance (`String text)))))
    [
      ("0x0", "0");
      ("0xf", "15");
      ("0x" ^ String.make 64 'f', U256.to_string U256.max_value);
    ];
  List.iter
    (fun (text, decimal) ->
      Alcotest.(check string)
        text decimal
        (Z.to_string (Result.get_ok (decode_state nonce (`String text)))))
    [
      ("0x0", "0"); ("0x1", "1"); ("0xffffffffffffffff", "18446744073709551615");
    ];
  List.iter
    (fun value ->
      expect_state_decode balance value;
      expect_state_decode nonce value)
    [ `String "0x"; `String "0x00"; `String "0x01"; `String "0xz"; `Null ];
  expect_state_decode balance (`String ("0x1" ^ String.make 64 '0'))

let test_storage_wire () =
  let key =
    "0xad3228b676f7d3cd4284a5443f17f1962b36e491b30a40b2405849e597ba5fb5"
  in
  List.iter
    (fun (slot, text) ->
      check_state_wire
        (Rpc.Read_storage { address = Address.zero; slot })
        "eth_getStorageAt"
        [ zero_address; `String text ])
    [
      (U256.zero, "0x0");
      (U256.one, "0x1");
      (U256.max_value, "0x" ^ String.make 64 'f');
      (Result.get_ok (U256.of_string key), key);
    ];
  Alcotest.(check bool)
    "slot overflow rejected" true
    (Result.is_error (U256.of_z (Z.shift_left Z.one 256)))

let test_storage_word () =
  let query = Rpc.Read_storage { address = Address.zero; slot = U256.one } in
  List.iter
    (fun text ->
      let value = Result.get_ok (decode_state query (`String text)) in
      Alcotest.(check string)
        "exact word" text
        (Hex.encode (U256.to_be_bytes value)))
    [
      "0x" ^ String.make 64 '0';
      "0x" ^ String.make 62 '0' ^ "42";
      "0x" ^ String.make 64 'f';
    ];
  List.iter
    (expect_state_decode query)
    [
      `String ("0x" ^ String.make 62 '0');
      `String ("0x" ^ String.make 66 '0');
      `String ("0X" ^ String.make 64 '0');
      `String ("0xg" ^ String.make 63 '0');
      `String "0x01";
      `String "0x1";
      `Int 0;
      `Null;
    ]

let test_state_envelope () =
  let decode =
    Rpc.decode_state_response ~id:7 ~block:state_block
      (Rpc.Read_code Address.zero)
  in
  List.iter
    (fun input ->
      match decode (Yojson.Safe.from_string input) with
      | Ok "" -> ()
      | _ -> Alcotest.failf "expected empty bytes for %s" input)
    [
      {|{"id":"7","result":"0x","error":null}|};
      {|{"jsonrpc":"2.0","id":7,"result":"0x"}|};
    ];
  List.iter
    (fun input ->
      match decode (Yojson.Safe.from_string input) with
      | Error (Error.Decode _) -> ()
      | _ -> Alcotest.failf "expected decode error for %s" input)
    [
      {|{"id":8,"result":"0x"}|};
      {|{"id":7,"jsonrpc":"1.0","result":"0x"}|};
      {|{"id":7}|};
      {|{"id":7,"error":false,"result":"0x"}|};
      "[]";
    ]

let test_state_revert_policy () =
  let query = Rpc.Read_call state_call in
  let reply code data =
    `Assoc
      [
        ("id", `Int 7);
        ("result", `String "0x");
        ( "error",
          `Assoc
            ([ ("code", `Int code); ("message", `String "node failure") ] @ data)
        );
      ]
  in
  let decode block = Rpc.decode_state_response ~id:7 ~block query in
  let expect_rpc code data expected_data =
    match decode state_block (reply code data) with
    | Error (Error.Rpc { code = actual; message = "node failure"; data }) ->
        Alcotest.(check int) "code" code actual;
        Alcotest.(check (option string)) "data" expected_data data
    | _ -> Alcotest.fail "expected original JSON-RPC error"
  in
  let hex = [ ("data", `Assoc [ ("data", `String "0x00ab") ]) ] in
  let expect_revert bytes = function
    | Error (Error.Reverted revert) ->
        Alcotest.(check bool)
          "revert bytes" true
          (Abi.equal_revert (Abi.decode_revert bytes) revert)
    | _ -> Alcotest.fail "expected revert"
  in
  expect_rpc (-32000) hex (Some "0x00ab");
  expect_rpc (-32001) [ ("data", `String "0x00ab") ] (Some "0x00ab");
  expect_rpc 3 [] None;
  expect_rpc 3 [ ("data", `String "0x1") ] (Some "0x1");
  expect_revert "\x00\xab" (decode state_block (reply 3 hex));
  expect_revert "" (decode state_block (reply 3 [ ("data", `String "0x") ]));
  expect_revert "\x00\xab"
    (decode (Rpc.State_block.Tag Block.Latest) (reply (-32000) hex));
  expect_revert "\x00\xab"
    (Rpc.decode_response ~id:7
       (Rpc.Call { call = state_call; block = Block.Latest })
       (reply (-32000) hex))

let tests =
  [
    Alcotest.test_case "tags" `Quick test_tag_roundtrip;
    Alcotest.test_case "state read envelopes" `Quick test_state_wire;
    Alcotest.test_case "state DATA and quantities" `Quick test_state_results;
    Alcotest.test_case "state response envelope" `Quick test_state_envelope;
    Alcotest.test_case "state call revert policy" `Quick
      test_state_revert_policy;
    Alcotest.test_case "storage slot wire quantities" `Quick test_storage_wire;
    Alcotest.test_case "storage result word width" `Quick test_storage_word;
    Alcotest.test_case "receipt without status" `Quick
      test_receipt_without_status;
    Alcotest.test_case "high-s authorization" `Quick test_high_s_authorization;
    Alcotest.test_case "block fixture" `Quick test_block_fixture;
    Alcotest.test_case "receipt fixture" `Quick test_receipt_fixture;
    Alcotest.test_case "log fixture" `Quick test_log_fixture;
    Alcotest.test_case "fee history fixture" `Quick test_fee_history_fixture;
    Alcotest.test_case "transaction fixture" `Quick test_transaction_fixture;
    Alcotest.test_case "request encoding" `Quick test_request_encoding;
    Alcotest.test_case "filter encoding" `Quick test_filter_encoding;
    Alcotest.test_case "response decoding" `Quick test_decode_response;
    Alcotest.test_case "at_block" `Quick test_at_block;
    Alcotest.test_case "subscription codecs" `Quick test_subscription_codecs;
    Alcotest.test_case "subscription notification" `Quick
      test_subscription_notification;
    Alcotest.test_case "subscription params" `Quick test_subscription_params;
  ]
