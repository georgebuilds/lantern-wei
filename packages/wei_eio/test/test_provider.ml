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

let submit_with_rpc_error ~raw code message =
  let transport =
    chain_transport (fun body ->
        if request_method body = "eth_sendRawTransaction" then
          error body code message
        else Alcotest.failf "unexpected method %s" (request_method body))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider ->
      Wei_eio.Provider.request provider (Rpc.Send_raw_transaction raw)

let test_already_known () =
  let raw = "\x02\x01\x02" in
  let expected = Keccak.hash raw in
  let hex = Hash.to_hex expected in
  List.iter
    (fun (code, message) ->
      match submit_with_rpc_error ~raw code message with
      | Ok hash -> Alcotest.(check string) message hex (Hash.to_hex hash)
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error)
    [
      (-32000, "already known");
      (-32000, "  AlreadyKnown\r\n");
      (-32010, "AlreadyKnown");
      (-32000, "known transaction");
      (-32000, "known transaction: " ^ String.sub hex 2 64);
      (-32000, "Known transaction: " ^ hex);
      (1000, "Already known transaction");
    ]

let test_submit_rejection () =
  let raw = "\x02\x01\x02" in
  let hex = Hash.to_hex (Keccak.hash raw) in
  List.iter
    (fun (code, message) ->
      match submit_with_rpc_error ~raw code message with
      | Error (Wei.Error.Rpc rejected) ->
          Alcotest.(check int) message code rejected.code;
          Alcotest.(check string) "RPC message" message rejected.message
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok _ -> Alcotest.failf "unexpected acknowledgment for %S" message)
    [
      (-32000, "unknown transaction");
      (-32602, "Unknown transaction type not supported");
      (-32000, "not an already known transaction");
      (-32000, "AlreadyKnown status unavailable");
      (-32000, "known transaction: " ^ hex ^ "; rejected");
      (-32000, "known transaction: 0x1234");
      (-32000, "known transaction: " ^ Hash.to_hex Hash.zero);
      (-32603, "already known");
      (-32005, "already known");
      (-32000, "replacement transaction underpriced");
    ]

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

let test_nested_chain_id () =
  Eio_mock.Backend.run_full (fun env ->
      let leaf id = mock (fun body -> result body (`String id)) in
      let retry = Wei_eio.Transport.retry ~clock:env#clock in
      let fallback = Wei_eio.Transport.fallback in
      let transport =
        fallback [ retry (leaf "0x1"); retry (fallback [ leaf "0x2" ]) ]
      in
      match Wei_eio.Provider.create transport with
      | Error (Error.Decode { method_ = "eth_chainId"; _ }) -> ()
      | _ -> Alcotest.fail "startup accepted a different chain under wrappers")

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

let expect_ok = function
  | Ok value -> value
  | Error error -> Alcotest.failf "%a" Error.pp error

let state_address = Address.zero
let pin_a = "0x" ^ String.make 64 'a'
let pin_b = "0x" ^ String.make 64 'b'

let state_pin ?require_canonical text =
  Rpc.State_block.by_hash ?require_canonical (hash text)

let state_mock_params body =
  let address = `String (Address.to_hex state_address) in
  let method_, args =
    match request_method body with
    | "eth_call" ->
        ("eth_call", [ `Assoc [ ("to", address); ("data", `String "0x") ] ])
    | "eth_getStorageAt" -> ("eth_getStorageAt", [ address; `String "0x1" ])
    | ("eth_getBalance" | "eth_getTransactionCount" | "eth_getCode") as method_
      ->
        (method_, [ address ])
    | method_ -> Alcotest.failf "unexpected state request %s" method_
  in
  match List.rev (request_params body) with
  | `Assoc (("blockHash", `String pin) :: flags) :: reversed_args
    when List.rev reversed_args = args ->
      let canonical =
        match flags with
        | [] | [ ("requireCanonical", `Bool false) ] -> false
        | [ ("requireCanonical", `Bool true) ] -> true
        | _ -> Alcotest.fail "unexpected canonicality field"
      in
      (method_, pin, canonical)
  | _ -> Alcotest.fail "unexpected state request parameters"

let test_state_reorg () =
  let head = ref pin_a and retained = ref true in
  let word suffix = "0x" ^ String.make 62 '0' ^ suffix in
  let transport =
    chain_transport (fun body ->
        let method_, pin, canonical = state_mock_params body in
        if pin <> pin_a && pin <> pin_b then error body (-32001) "unknown block"
        else if canonical && pin <> !head then
          error body (-32000) "not canonical"
        else if pin = pin_a && not !retained then
          error body (-32000) "state unavailable"
        else
          let first = pin = pin_a in
          let value =
            match method_ with
            | "eth_call" -> if first then "0x0001" else "0x0002"
            | "eth_getBalance" -> if first then "0x3" else "0x4"
            | "eth_getTransactionCount" -> if first then "0x5" else "0x6"
            | "eth_getCode" -> if first then "0x0007" else "0x0008"
            | "eth_getStorageAt" -> word (if first then "09" else "0a")
            | _ -> assert false
          in
          result body (`String value))
  in
  let provider = expect_ok (Wei_eio.Provider.create transport) in
  let module Case = struct
    type t = Check : 'a Rpc.state_read * ('a -> string) * string * string -> t
  end in
  let open Case in
  let cases =
    [
      Check
        ( Rpc.Read_call (Rpc.Call.make ~to_:state_address ~data:"" ()),
          Hex.encode,
          "0x0001",
          "0x0002" );
      Check (Rpc.Read_balance state_address, U256.to_hex, "0x3", "0x4");
      Check (Rpc.Read_nonce state_address, Hex.encode_quantity, "0x5", "0x6");
      Check (Rpc.Read_code state_address, Hex.encode, "0x0007", "0x0008");
      Check
        ( Rpc.Read_storage { address = state_address; slot = U256.one },
          (fun value -> Hex.encode (U256.to_be_bytes value)),
          word "09",
          word "0a" );
    ]
  in
  let check_success pin first require_canonical =
    let block = state_pin ?require_canonical pin in
    List.iter
      (fun (Check (query, encode, a, b)) ->
        Alcotest.(check string)
          "branch value"
          (if first then a else b)
          (Wei_eio.Provider.request_state provider ~block query
          |> expect_ok |> encode))
      cases
  in
  let check_error pin require_canonical expected_code expected_message =
    let block = state_pin ?require_canonical pin in
    List.iter
      (fun (Check (query, _, _, _)) ->
        match Wei_eio.Provider.request_state provider ~block query with
        | Error (Error.Rpc { code; message; data = None }) ->
            Alcotest.(check int) "node code" expected_code code;
            Alcotest.(check string) "node message" expected_message message
        | _ -> Alcotest.fail "expected node error")
      cases
  in
  List.iter (check_success pin_a true) [ None; Some false; Some true ];
  head := pin_b;
  List.iter (check_success pin_b false) [ None; Some false; Some true ];
  List.iter (check_success pin_a true) [ None; Some false ];
  check_error pin_a (Some true) (-32000) "not canonical";
  retained := false;
  check_error pin_a None (-32000) "state unavailable";
  List.iter
    (fun flag ->
      check_error ("0x" ^ String.make 64 'c') flag (-32001) "unknown block")
    [ None; Some false; Some true ]

let test_state_transport () =
  let module T = Wei_eio.Transport in
  let module P = Wei_eio.Provider in
  let block = state_pin ~require_canonical:true pin_a in
  let query = Rpc.Read_call (Rpc.Call.make ~to_:state_address ~data:"" ()) in
  let policy =
    T.{ max_attempts = 2; base_delay_s = 0.; max_delay_s = 0.; jitter_s = 0. }
  in
  let check ~primary ~attempts ~fallback ~ranked verify =
    Eio_mock.Backend.run_full (fun env ->
        let seen = ref [] and next = ref primary in
        let leaf name handler =
          T.of_fun ~name (fun body ->
              if request_method body = "eth_chainId" then
                Ok (result body (`String "0x1"))
              else
                let method_, pin, canonical = state_mock_params body in
                if method_ <> "eth_call" || pin <> pin_a || not canonical then
                  Alcotest.fail "request changed during transport";
                seen := (name, body) :: !seen;
                handler body)
        in
        let primary =
          leaf "primary" (fun body ->
              match !next with
              | [] -> Alcotest.fail "unexpected primary attempt"
              | reply :: rest ->
                  next := rest;
                  reply body)
        in
        let secondary =
          leaf "secondary" (fun body -> Ok (result body (`String "0x00ab")))
        in
        let transport =
          T.fallback
            [
              T.retry ~clock:env#clock ~policy primary; T.fallback [ secondary ];
            ]
        in
        let provider = expect_ok (P.create transport) in
        verify (P.request_state provider ~block query);
        let calls = List.rev !seen in
        Alcotest.(check (list string))
          "state attempts"
          (List.init attempts (fun _ -> "primary")
          @ if fallback then [ "secondary" ] else [])
          (List.map fst calls);
        let envelope =
          Rpc.encode_state ~id:1 ~block query |> Yojson.Safe.to_string
        in
        List.iter
          (fun (_, body) ->
            Alcotest.(check string) "exact replay" envelope body)
          calls;
        if ranked then (
          seen := [];
          Alcotest.(check string)
            "ranked result" "\x00\xab"
            (expect_ok (P.request_state provider ~block query));
          Alcotest.(check (list string))
            "ranked order" [ "secondary" ] (List.map fst !seen);
          match !seen with
          | [ (_, body) ] ->
              Alcotest.(check bool)
                "next request id" true
                (request_id body = `Int 2)
          | _ -> assert false))
  in
  let timeout _ = Error Error.Timeout in
  let rate_limit _ =
    Error (Error.Http_status { status = 429; retry_after_s = Some 0. })
  in
  let oversized _ = Error (Error.Oversized_response { limit = 5 }) in
  let ok body = Ok (result body (`String "0x00ab")) in
  let success result =
    Alcotest.(check string) "pinned response" "\x00\xab" (expect_ok result)
  in
  check ~primary:[ timeout; ok ] ~attempts:2 ~fallback:false ~ranked:false
    success;
  check ~primary:[ timeout; rate_limit ] ~attempts:2 ~fallback:true ~ranked:true
    success;
  check ~primary:[ oversized ] ~attempts:1 ~fallback:true ~ranked:true success;
  List.iter
    (fun (code, message) ->
      let response body = Ok (error body code message) in
      check ~primary:[ response ] ~attempts:1 ~fallback:false ~ranked:false
        (function
        | Error (Error.Rpc { code = actual; message = text; _ }) ->
            Alcotest.(check int) "code" code actual;
            Alcotest.(check string) "message" message text
        | _ -> Alcotest.fail "expected upstream JSON-RPC error"))
    [
      (-32602, "block objects unsupported");
      (-32001, "unknown block");
      (-32000, "not canonical");
      (-32005, "rate limited");
      (3, "already known");
    ];
  check
    ~primary:
      [
        (fun _ ->
          Ok {|{"id":1,"error":{"code":3,"message":"reverted","data":"0x"}}|});
      ]
    ~attempts:1 ~fallback:false ~ranked:false
    (function
      | Error (Error.Reverted Abi.Empty) -> ()
      | _ -> Alcotest.fail "expected an empty revert");
  List.iter
    (fun response ->
      check ~primary:[ response ] ~attempts:1 ~fallback:false ~ranked:false
        (function
        | Error (Error.Decode _) -> ()
        | _ -> Alcotest.fail "expected decode failure"))
    [
      (fun body -> Ok (result body `Null));
      (fun _ -> Ok {|{"id":2,"result":"0x"}|});
    ];
  check
    ~primary:[ (fun _ -> Ok "{") ]
    ~attempts:1 ~fallback:false ~ranked:false
    (function
      | Error (Error.Transport { reason = Malformed_response _; _ }) -> ()
      | _ -> Alcotest.fail "expected malformed JSON")

let test_legacy_request_at () =
  let module P = Wei_eio.Provider in
  let seen = ref [] in
  let provider =
    chain_transport (fun body ->
        let method_ = request_method body in
        seen := (method_, request_params body) :: !seen;
        match method_ with
        | "eth_call" -> result body (`String "0x")
        | "eth_getBalance" | "eth_getTransactionCount" | "eth_estimateGas"
        | "eth_blockNumber" ->
            result body (`String "0x1")
        | _ -> Alcotest.failf "unexpected method %s" method_)
    |> P.create |> expect_ok
  in
  let call = Rpc.Call.make ~to_:state_address ~data:"" () in
  let module Case = struct
    type t =
      | Check : 'a Rpc.request * Yojson.Safe.t list * Yojson.Safe.t list -> t
  end in
  let open Case in
  let addr = `String (Address.to_hex state_address) in
  let args = `Assoc [ ("to", addr); ("data", `String "0x") ] in
  let latest = `String "latest" and override = `String "finalized" in
  List.iter
    (fun (Check (query, original, overridden)) ->
      ignore (expect_ok (P.request provider query));
      ignore (expect_ok (P.request_at provider query));
      ignore (expect_ok (P.request_at provider ~block:Block.Finalized query));
      let method_ = Rpc.method_ query in
      Alcotest.(check bool)
        method_ true
        (!seen
        = [ (method_, overridden); (method_, original); (method_, original) ]);
      seen := [])
    [
      Check
        ( Rpc.Balance { address = state_address; block = Block.Latest },
          [ addr; latest ],
          [ addr; override ] );
      Check
        ( Rpc.Nonce { address = state_address; block = Block.Latest },
          [ addr; latest ],
          [ addr; override ] );
      Check
        ( Rpc.Call { call; block = Block.Latest },
          [ args; latest ],
          [ args; override ] );
      Check
        (Rpc.Estimate_gas { call; block = None }, [ args ], [ args; override ]);
      Check (Rpc.Block_number, [], []);
    ]

let test_wait_for_receipt_invalid_floats () =
  Eio_mock.Backend.run_full (fun env ->
      let provider =
        chain_transport (fun body -> result body `Null)
        |> Wei_eio.Provider.create |> expect_ok
      in
      List.iter
        (fun poll_interval_s ->
          match
            Wei_eio.Provider.wait_for_receipt provider ~clock:env#clock
              ~poll_interval_s Hash.zero
          with
          | exception Invalid_argument _ -> ()
          | _ -> Alcotest.fail "invalid poll_interval_s was accepted")
        [ Float.nan; Float.infinity; 0.0; -1.0 ];
      List.iter
        (fun timeout_s ->
          match
            Wei_eio.Provider.wait_for_receipt provider ~clock:env#clock
              ~timeout_s Hash.zero
          with
          | exception Invalid_argument _ -> ()
          | _ -> Alcotest.fail "invalid timeout_s was accepted")
        [ Float.nan; Float.infinity; Float.neg_infinity; 0.0; -1.0 ])

let tests =
  [
    Alcotest.test_case "chain id" `Quick test_chain_id;
    Alcotest.test_case "chain id under retry and fallback" `Quick
      test_nested_chain_id;
    Alcotest.test_case "legacy request_at dispatch" `Quick
      test_legacy_request_at;
    Alcotest.test_case "state reads across a modeled reorg" `Quick
      test_state_reorg;
    Alcotest.test_case "state transport replay boundary" `Quick
      test_state_transport;
    Alcotest.test_case "multicall value overflow" `Quick
      test_multicall_value_overflow;
    Alcotest.test_case "all endpoint chain ids" `Quick
      test_all_endpoints_chain_id;
    Alcotest.test_case "balance" `Quick test_balance;
    Alcotest.test_case "read block" `Quick test_read_block;
    Alcotest.test_case "multicall" `Quick test_multicall;
    Alcotest.test_case "multicall failure" `Quick test_multicall_failure;
    Alcotest.test_case "already known" `Quick test_already_known;
    Alcotest.test_case "raw submission rejection" `Quick test_submit_rejection;
    Alcotest.test_case "wait for receipt" `Quick test_wait_for_receipt;
    Alcotest.test_case "wait for receipt timeout" `Quick
      test_wait_for_receipt_timeout;
    Alcotest.test_case "receipt timeout during RPC" `Quick
      test_wait_for_receipt_slow_rpc;
    Alcotest.test_case "receipt timeout after synchronous RPC" `Quick
      test_wait_for_receipt_late_synchronous_rpc;
    Alcotest.test_case "wait_for_receipt invalid float bounds" `Quick
      test_wait_for_receipt_invalid_floats;
  ]

let () = Alcotest.run "wei_eio_provider" [ ("provider", tests) ]
