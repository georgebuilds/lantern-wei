let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

let hex_zeros count = "0x" ^ String.make (count * 2) '0'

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

let mock handler =
  Wei_eio.Transport.of_fun ~name:"mock" (fun body -> Ok (handler body))

let chain_transport handler =
  mock (fun body ->
      if request_method body = "eth_chainId" then result body (`String "0x1")
      else handler body)

let receipt_json =
  `Assoc
    [
      ("transactionHash", `String ("0x" ^ String.make 64 'a'));
      ("transactionIndex", `String "0x0");
      ("blockHash", `String ("0x" ^ String.make 64 'b'));
      ("blockNumber", `String "0xf");
      ("from", `String ("0x" ^ String.make 40 'c'));
      ("to", `String ("0x" ^ String.make 40 'd'));
      ("cumulativeGasUsed", `String "0x5208");
      ("gasUsed", `String "0x5208");
      ("effectiveGasPrice", `String "0x1");
      ("contractAddress", `Null);
      ("logs", `List []);
      ("logsBloom", `String (hex_zeros 256));
      ("status", `String "0x1");
      ("type", `String "0x2");
    ]

let test_chain_id () =
  let transport = mock (fun body -> result body (`String "0x1")) in
  (match Wei_eio.Provider.create ~chain_id:Z.one transport with
  | Ok provider ->
      Alcotest.(check string)
        "chain id" "1"
        (Z.to_string (Wei_eio.Provider.chain_id provider))
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error);
  match Wei_eio.Provider.create ~chain_id:(Z.of_int 2) transport with
  | Error (Wei.Error.Decode _) -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok _ -> Alcotest.fail "a chain mismatch should fail"

let test_balance () =
  let transport =
    chain_transport (fun body ->
        if request_method body = "eth_getBalance" then
          result body (`String "0xde0b6b3a7640000")
        else Alcotest.failf "unexpected method %s" (request_method body))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Provider.request provider
          (Rpc.Balance
             {
               address = address ("0x" ^ String.make 40 'a');
               block = Block.Latest;
             })
      with
      | Ok balance ->
          Alcotest.(check string)
            "balance" "1000000000000000000" (U256.to_string balance)
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error)

let test_read_block () =
  let seen = ref [] in
  let transport =
    chain_transport (fun body ->
        seen := request_params body :: !seen;
        result body (`String "0x1"))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Provider.request_at ~block:Block.Finalized provider
          (Rpc.Balance
             {
               address = address ("0x" ^ String.make 40 'a');
               block = Block.Latest;
             })
      with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ -> (
          match !seen with
          | [ [ _; `String "finalized" ] ] -> ()
          | _ -> Alcotest.fail "the block tag was not replaced"))

let multicall_tree target =
  let open Multicall in
  call ~target ~name:"value" ~returns:Abi.uint256 Abi.[] Fun.id

let test_multicall () =
  let target = address ("0x" ^ String.make 40 'e') in
  let return_data =
    Abi.encode
      (Abi.Array (Abi.tuple2 Abi.bool Abi.bytes))
      [
        ( true,
          Abi.encode Abi.uint256 (U256.of_int 42 |> Result.get_ok)
          |> Result.get_ok );
      ]
    |> Result.get_ok
  in
  let transport =
    chain_transport (fun body ->
        if request_method body = "eth_call" then
          result body (`String (Hex.encode return_data))
        else Alcotest.failf "unexpected method %s" (request_method body))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> (
      match Wei_eio.Provider.multicall provider (multicall_tree target) with
      | Ok value -> Alcotest.(check string) "value" "42" (U256.to_string value)
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error)

let test_multicall_failure () =
  let target = address ("0x" ^ String.make 40 'e') in
  let return_data =
    Abi.encode
      (Abi.Array (Abi.tuple2 Abi.bool Abi.bytes))
      [ (false, Abi.encode_reason "nope") ]
    |> Result.get_ok
  in
  let transport =
    chain_transport (fun body ->
        if request_method body = "eth_call" then
          result body (`String (Hex.encode return_data))
        else Alcotest.failf "unexpected method %s" (request_method body))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> (
      match Wei_eio.Provider.multicall provider (multicall_tree target) with
      | Error (Wei.Error.Reverted (Wei.Error.Reason "nope")) -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ -> Alcotest.fail "a failed sub-call should fail")

let test_already_known () =
  let raw = "\x02\x01\x02" in
  let transport =
    chain_transport (fun body ->
        if request_method body = "eth_sendRawTransaction" then
          error body (-32000) "already known"
        else Alcotest.failf "unexpected method %s" (request_method body))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Provider.request provider (Rpc.Send_raw_transaction raw)
      with
      | Ok hash ->
          Alcotest.(check bool) "hash" true (Hash.equal hash (Keccak.hash raw))
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error)

let test_wait_for_receipt () =
  Eio_mock.Backend.run_full (fun env ->
      let receipts = ref 0 in
      let transport =
        chain_transport (fun body ->
            match request_method body with
            | "eth_getTransactionReceipt" ->
                incr receipts;
                if !receipts = 1 then result body `Null
                else result body receipt_json
            | "eth_blockNumber" -> result body (`String "0x10")
            | method_ -> Alcotest.failf "unexpected method %s" method_)
      in
      match Wei_eio.Provider.create transport with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          match
            Wei_eio.Provider.wait_for_receipt ~clock:env#clock ~confirmations:2
              ~poll_interval_s:0.1 provider
              (hash ("0x" ^ String.make 64 'a'))
          with
          | Ok receipt ->
              Alcotest.(check string)
                "block" "15"
                (Z.to_string receipt.block_number);
              Alcotest.(check int) "receipt polls" 2 !receipts
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error))

let test_wait_for_receipt_timeout () =
  Eio_mock.Backend.run_full (fun env ->
      let transport =
        chain_transport (fun body ->
            if request_method body = "eth_getTransactionReceipt" then
              result body `Null
            else Alcotest.failf "unexpected method %s" (request_method body))
      in
      match Wei_eio.Provider.create transport with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          match
            Wei_eio.Provider.wait_for_receipt ~clock:env#clock ~timeout_s:0.05
              ~poll_interval_s:0.01 provider
              (hash ("0x" ^ String.make 64 'a'))
          with
          | Error (Wei.Error.Transport { reason = Wei.Error.Timeout; _ }) -> ()
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ -> Alcotest.fail "a receipt timeout should fail"))

let test_wait_for_receipt_slow_rpc () =
  Eio_mock.Backend.run_full (fun env ->
      let transport =
        chain_transport (fun body ->
            match request_method body with
            | "eth_getTransactionReceipt" -> result body receipt_json
            | "eth_blockNumber" ->
                Eio.Time.sleep env#clock 1.;
                result body (`String "0x10")
            | method_ -> Alcotest.failf "unexpected method %s" method_)
      in
      match Wei_eio.Provider.create transport with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          match
            Wei_eio.Provider.wait_for_receipt ~clock:env#clock ~confirmations:2
              ~timeout_s:0.05 provider
              (hash ("0x" ^ String.make 64 'a'))
          with
          | Error (Wei.Error.Transport { reason = Wei.Error.Timeout; _ }) -> ()
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ -> Alcotest.fail "a late confirmation must time out"))

let test_wait_for_receipt_late_synchronous_rpc () =
  Eio_mock.Backend.run_full (fun _env ->
      let clock = Eio_mock.Clock.make () in
      let transport =
        chain_transport (fun body ->
            match request_method body with
            | "eth_getTransactionReceipt" ->
                Eio_mock.Clock.set_time clock 1.;
                result body receipt_json
            | method_ -> Alcotest.failf "unexpected method %s" method_)
      in
      match Wei_eio.Provider.create transport with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> (
          match
            Wei_eio.Provider.wait_for_receipt ~clock ~timeout_s:0.05 provider
              (hash ("0x" ^ String.make 64 'a'))
          with
          | Error (Wei.Error.Transport { reason = Wei.Error.Timeout; _ }) -> ()
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp error
          | Ok _ -> Alcotest.fail "a late synchronous receipt must time out"))

let test_all_endpoints_chain_id () =
  let first = mock (fun body -> result body (`String "0x1")) in
  let second = mock (fun body -> result body (`String "0x2")) in
  let transport = Wei_eio.Transport.fallback [ first; second ] in
  (match Wei_eio.Provider.create ~chain_id:Z.one transport with
  | Error (Wei.Error.Decode _) -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok _ -> Alcotest.fail "a mixed chain id should fail");
  let same = mock (fun body -> result body (`String "0x1")) in
  let transport = Wei_eio.Transport.fallback [ first; same ] in
  match Wei_eio.Provider.create ~chain_id:Z.one transport with
  | Ok _ -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error

let test_multicall_value_overflow () =
  let target = address ("0x" ^ String.make 40 'e') in
  let open Multicall in
  let tree =
    both
      (call ~target ~value:U256.max_value ~name:"a" ~returns:Abi.uint256
         Abi.[]
         Fun.id)
      (call ~target ~value:U256.max_value ~name:"b" ~returns:Abi.uint256
         Abi.[]
         Fun.id)
  in
  let transport =
    chain_transport (fun _body ->
        Alcotest.fail "eth_call should not run after a value overflow")
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> (
      match Wei_eio.Provider.multicall provider tree with
      | Error (Wei.Error.Encode { method_ = "eth_call"; _ }) -> ()
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ -> Alcotest.fail "a value overflow was ignored")

let tests =
  [
    Alcotest.test_case "chain id" `Quick test_chain_id;
    Alcotest.test_case "multicall value overflow" `Quick
      test_multicall_value_overflow;
    Alcotest.test_case "all endpoint chain ids" `Quick
      test_all_endpoints_chain_id;
    Alcotest.test_case "balance" `Quick test_balance;
    Alcotest.test_case "read block" `Quick test_read_block;
    Alcotest.test_case "multicall" `Quick test_multicall;
    Alcotest.test_case "multicall failure" `Quick test_multicall_failure;
    Alcotest.test_case "already known" `Quick test_already_known;
    Alcotest.test_case "wait for receipt" `Quick test_wait_for_receipt;
    Alcotest.test_case "wait for receipt timeout" `Quick
      test_wait_for_receipt_timeout;
    Alcotest.test_case "receipt timeout during RPC" `Quick
      test_wait_for_receipt_slow_rpc;
    Alcotest.test_case "receipt timeout after synchronous RPC" `Quick
      test_wait_for_receipt_late_synchronous_rpc;
  ]

let () = Alcotest.run "wei_eio_provider" [ ("provider", tests) ]
