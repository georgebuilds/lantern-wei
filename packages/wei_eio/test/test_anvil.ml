let read_fixture relative =
  let candidates =
    [ relative; Filename.concat "packages/wei_eio/test" relative ]
  in
  match List.find_opt Sys.file_exists candidates with
  | None -> failwith (Printf.sprintf "fixture %s is missing" relative)
  | Some path ->
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in channel)
        (fun () ->
          String.trim (really_input_string channel (in_channel_length channel)))

let multicall_runtime () =
  read_fixture (Filename.concat "fixtures" "multicall3_runtime.hex")

let test_token_creation () =
  read_fixture (Filename.concat "contracts" "test_token.creation.hex")

let account = "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"

let account_key =
  "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"

let recipient = "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"

let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let strip_0x text =
  if String.length text >= 2 && String.sub text 0 2 = "0x" then
    String.sub text 2 (String.length text - 2)
  else text

let raw transport method_ params =
  let body =
    `Assoc
      [
        ("jsonrpc", `String "2.0");
        ("id", `Int 1);
        ("method", `String method_);
        ("params", `List params);
      ]
    |> Yojson.Safe.to_string
  in
  match Wei_eio.Transport.send transport body with
  | Error error ->
      Alcotest.failf "raw request %s failed: %a" method_ Wei.Error.pp_transport
        error
  | Ok body -> (
      match Yojson.Safe.from_string body with
      | `Assoc fields -> (
          match List.assoc_opt "result" fields with
          | Some result -> result
          | None ->
              Alcotest.failf "raw request %s returned no result: %s" method_
                body)
      | _ -> Alcotest.failf "raw request %s returned malformed JSON" method_)

let string_result = function
  | `String text -> text
  | json ->
      Alcotest.failf "expected a string result, got %s"
        (Yojson.Safe.to_string json)

let find_free_port () =
  let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close socket)
    (fun () ->
      Unix.setsockopt socket Unix.SO_REUSEADDR true;
      Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname socket with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> failwith "the test socket is not TCP")

let wait_for_port port =
  let address = Unix.ADDR_INET (Unix.inet_addr_loopback, port) in
  let rec loop attempts =
    if attempts = 0 then failwith "anvil did not open its port"
    else
      let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Fun.protect
        ~finally:(fun () -> Unix.close socket)
        (fun () ->
          try Unix.connect socket address
          with Unix.Unix_error _ ->
            Unix.sleepf 0.05;
            loop (attempts - 1))
  in
  loop 100

let find_anvil () =
  match Sys.getenv_opt "ANVIL_BIN" with
  | Some path -> Some path
  | None ->
      if Sys.command "command -v anvil >/dev/null 2>&1" = 0 then Some "anvil"
      else None

let deploy_test_token ~transport ~clock ~provider =
  let supply = u256 "1000000000000000000000000" in
  let init_code =
    "0x"
    ^ strip_0x (test_token_creation ())
    ^ strip_0x (Hex.encode (U256.to_be_bytes supply))
  in
  let transaction_hash =
    raw transport "eth_sendTransaction"
      [
        `Assoc
          [
            ("from", `String account);
            ("data", `String init_code);
            ("gas", `String "0x2dc6c0");
          ];
      ]
    |> string_result |> hash
  in
  match
    Wei_eio.Provider.wait_for_receipt ~clock ~poll_interval_s:0.05 provider
      transaction_hash
  with
  | Error error -> Alcotest.failf "token deployment: %a" Wei.Error.pp error
  | Ok receipt -> (
      match receipt.Receipt.contract_address with
      | None -> Alcotest.fail "the token deployment has no contract address"
      | Some address -> address)

let anvil_wallet provider =
  let key =
    match Signature.secret_key_of_hex account_key with
    | Ok key -> key
    | Error error ->
        Alcotest.failf "invalid Anvil account key: %a" Signature.pp_error error
  in
  let signer =
    {
      Wei_eio.Wallet.address = Signature.address key;
      sign =
        (fun unsigned ->
          match Transaction.signing_hash unsigned with
          | Error error ->
              Error
                (Wei.Error.Signer
                   (Format.asprintf "%a" Transaction.pp_error error))
          | Ok digest -> Ok (Signature.sign key digest));
    }
  in
  Wei_eio.Wallet.create provider signer

let run_suite ~clock ~transport =
  match Wei_eio.Provider.create ~chain_id:(Z.of_int 31337) transport with
  | Error error -> Alcotest.failf "provider: %a" Wei.Error.pp error
  | Ok provider ->
      let token_address = deploy_test_token ~transport ~clock ~provider in
      let token = Test_token.at token_address in
      let account_address = address account in
      let recipient_address = address recipient in
      let wallet = anvil_wallet provider in
      let test_token_balance () =
        match
          Wei_eio.Provider.read provider
            (Test_token.balance_of token account_address)
        with
        | Error error -> Alcotest.failf "balanceOf: %a" Wei.Error.pp error
        | Ok balance ->
            Alcotest.(check string)
              "initial supply" "1000000000000000000000000"
              (U256.to_string balance)
      in
      let test_token_transfer () =
        let amount = u256 "12345" in
        match
          Wei_eio.Wallet.write wallet
            (Test_token.transfer token recipient_address amount)
        with
        | Error error -> Alcotest.failf "transfer: %a" Wei.Error.pp error
        | Ok transaction_hash -> (
            match
              Wei_eio.Provider.wait_for_receipt ~clock ~poll_interval_s:0.05
                provider transaction_hash
            with
            | Error error ->
                Alcotest.failf "transfer receipt: %a" Wei.Error.pp error
            | Ok receipt -> (
                Alcotest.(check bool)
                  "transfer succeeded" true
                  (Receipt.succeeded receipt);
                (match
                   Wei_eio.Provider.read provider
                     (Test_token.balance_of token recipient_address)
                 with
                | Error error ->
                    Alcotest.failf "recipient balance: %a" Wei.Error.pp error
                | Ok balance ->
                    Alcotest.(check string)
                      "recipient balance" (U256.to_string amount)
                      (U256.to_string balance));
                (match
                   Wei_eio.Provider.read provider
                     (Test_token.balance_of token account_address)
                 with
                | Error error ->
                    Alcotest.failf "sender balance: %a" Wei.Error.pp error
                | Ok balance ->
                    Alcotest.(check string)
                      "sender balance" "999999999999999999987655"
                      (U256.to_string balance));
                match receipt.Receipt.logs with
                | [] -> Alcotest.fail "the transfer emitted no logs"
                | log :: _ -> (
                    match Test_token.Transfer.decode log with
                    | Error error ->
                        Alcotest.failf "Transfer.decode: %a" Wei.Event.pp_error
                          error
                    | Ok event ->
                        Alcotest.(check bool)
                          "log sender" true
                          (Address.equal event.Test_token.Transfer.from
                             account_address);
                        Alcotest.(check bool)
                          "log recipient" true
                          (Address.equal event.to_ recipient_address);
                        Alcotest.(check string)
                          "log amount" (U256.to_string amount)
                          (U256.to_string event.value))))
      in
      let test_token_filter () =
        let filter =
          Test_token.Transfer.filter ~from:[ account_address ]
            ~to_:[ recipient_address ] ()
        in
        let filter : Wei.Log.filter =
          { filter with address = [ token_address ] }
        in
        match Wei_eio.Provider.request provider (Rpc.Logs filter) with
        | Error error -> Alcotest.failf "eth_getLogs: %a" Wei.Error.pp error
        | Ok [] -> Alcotest.fail "the transfer filter matched no logs"
        | Ok logs -> (
            match Test_token.Transfer.decode (List.hd logs) with
            | Error error ->
                Alcotest.failf "filtered Transfer.decode: %a" Wei.Event.pp_error
                  error
            | Ok event ->
                Alcotest.(check string)
                  "filtered amount" "12345"
                  (U256.to_string event.value))
      in
      let test_token_revert () =
        let too_much = u256 "1000000000000000000000000000000" in
        let data =
          match
            Call.encode (Test_token.transfer token recipient_address too_much)
          with
          | Ok data -> data
          | Error error -> Alcotest.failf "encode: %a" Abi.pp_error error
        in
        let call =
          Rpc.Call.make ~from:account_address ~to_:token_address ~data ()
        in
        match
          Wei_eio.Provider.request provider
            (Rpc.Call { call; block = Block.Latest })
        with
        | Ok _ -> Alcotest.fail "the transfer should revert"
        | Error error -> (
            match error with
            | Wei.Error.Reverted revert -> (
                match Test_token.decode_error revert with
                | Test_token.Insufficient_balance { sender; balance; needed } ->
                    Alcotest.(check bool)
                      "revert sender" true
                      (Address.equal sender account_address);
                    Alcotest.(check string)
                      "revert balance" "999999999999999999987655"
                      (U256.to_string balance);
                    Alcotest.(check string)
                      "revert needed" (U256.to_string too_much)
                      (U256.to_string needed)
                | Test_token.Invalid_recipient _ | Test_token.Unknown _ ->
                    Alcotest.fail "the revert decoded to the wrong error")
            | _ -> Alcotest.failf "expected a revert: %a" Wei.Error.pp error)
      in
      let test_chain () =
        Alcotest.(check string)
          "chain id" "31337"
          (Z.to_string (Wei_eio.Provider.chain_id provider));
        match Wei_eio.Provider.request provider Rpc.Block_number with
        | Ok number ->
            Alcotest.(check bool) "head" true (Z.compare number Z.zero >= 0)
        | Error error -> Alcotest.failf "block number: %a" Wei.Error.pp error
      in
      let test_balance () =
        match
          Wei_eio.Provider.request provider
            (Rpc.Balance { address = address account; block = Block.Latest })
        with
        | Ok balance ->
            Alcotest.(check bool)
              "balance" true
              (U256.compare balance (u256 "9999000000000000000000") > 0)
        | Error error -> Alcotest.failf "balance: %a" Wei.Error.pp error
      in
      let test_fee_history () =
        match
          Wei_eio.Provider.request provider
            (Rpc.Fee_history
               {
                 block_count = Z.of_int 2;
                 newest_block = Block.Latest;
                 reward_percentiles = [];
               })
        with
        | Ok history ->
            Alcotest.(check bool)
              "base fees" true
              (List.length history.Rpc.Fee_history.base_fee_per_gas >= 2)
        | Error error -> Alcotest.failf "fee history: %a" Wei.Error.pp error
      in
      let test_contract_call () =
        let target = address "0x000000000000000000000000000000000000002a" in
        ignore
          (raw transport "anvil_setCode"
             [
               `String (Address.to_hex target); `String "0x602a60005260206000f3";
             ]);
        match
          Wei_eio.Provider.request provider
            (Rpc.Call
               {
                 call = Rpc.Call.make ~to_:target ~data:"" ();
                 block = Block.Latest;
               })
        with
        | Error error -> Alcotest.failf "eth_call: %a" Wei.Error.pp error
        | Ok data -> (
            match Abi.decode Abi.uint256 data with
            | Ok value ->
                Alcotest.(check string)
                  "call result" "42" (U256.to_string value)
            | Error error -> Alcotest.failf "call decode: %a" Abi.pp_error error
            )
      in
      let test_multicall () =
        ignore
          (raw transport "anvil_setCode"
             [
               `String (Address.to_hex Multicall.address);
               `String (multicall_runtime ());
             ]);
        let open Multicall in
        let tree =
          let+ block_number =
            call ~target:Multicall.address ~name:"getBlockNumber"
              ~returns:Abi.uint256
              Abi.[]
              Fun.id
          and+ chain_id =
            call ~target:Multicall.address ~name:"getChainId"
              ~returns:Abi.uint256
              Abi.[]
              Fun.id
          in
          (block_number, chain_id)
        in
        match Wei_eio.Provider.multicall provider tree with
        | Error error -> Alcotest.failf "multicall: %a" Wei.Error.pp error
        | Ok (block_number, chain_id) ->
            Alcotest.(check string)
              "multicall chain id" "31337" (U256.to_string chain_id);
            Alcotest.(check bool)
              "multicall block number" true
              (Z.compare (U256.to_z block_number) Z.zero >= 0)
      in
      let test_aggregate3_value () =
        let tree =
          Multicall.call ~target:Multicall.address ~value:U256.zero
            ~name:"getChainId" ~returns:Abi.uint256
            Abi.[]
            Fun.id
        in
        match Wei_eio.Provider.multicall provider tree with
        | Error error -> Alcotest.failf "aggregate3Value: %a" Wei.Error.pp error
        | Ok chain_id ->
            Alcotest.(check string)
              "aggregate3Value chain id" "31337" (U256.to_string chain_id)
      in
      let test_block_reads () =
        match Wei_eio.Provider.request provider Rpc.Block_number with
        | Error error -> Alcotest.failf "block number: %a" Wei.Error.pp error
        | Ok number -> (
            match
              Wei_eio.Provider.request provider
                (Rpc.Block_by_number { number = Block.Number number })
            with
            | Error error -> Alcotest.failf "block: %a" Wei.Error.pp error
            | Ok None -> Alcotest.fail "the head block is missing"
            | Ok (Some block) -> (
                match
                  Wei_eio.Provider.request provider
                    (Rpc.Block_by_hash { hash = block.Block.header.hash })
                with
                | Error error ->
                    Alcotest.failf "block by hash: %a" Wei.Error.pp error
                | Ok (Some by_hash) ->
                    Alcotest.(check bool)
                      "same block" true
                      (Block.equal block by_hash)
                | Ok None -> Alcotest.fail "the block hash is missing"))
      in
      let test_receipt () =
        let before =
          match Wei_eio.Provider.request provider Rpc.Block_number with
          | Ok number -> number
          | Error error -> Alcotest.failf "block number: %a" Wei.Error.pp error
        in
        let transaction_hash =
          raw transport "eth_sendTransaction"
            [
              `Assoc
                [
                  ("from", `String account);
                  ("to", `String "0x000000000000000000000000000000000000002b");
                  ("value", `String "0x1");
                  ("gas", `String "0x5208");
                ];
            ]
          |> string_result |> hash
        in
        match
          Wei_eio.Provider.wait_for_receipt ~clock ~poll_interval_s:0.05
            provider transaction_hash
        with
        | Error error -> Alcotest.failf "receipt: %a" Wei.Error.pp error
        | Ok receipt ->
            Alcotest.(check bool)
              "receipt success" true
              (Receipt.succeeded receipt);
            Alcotest.(check bool)
              "new block" true
              (Z.compare receipt.block_number before > 0)
      in
      let test_logs () =
        let log_contract =
          address "0x000000000000000000000000000000000000002c"
        in
        ignore
          (raw transport "anvil_setCode"
             [ `String (Address.to_hex log_contract); `String "0x60006000a0" ]);
        let before =
          match Wei_eio.Provider.request provider Rpc.Block_number with
          | Ok number -> number
          | Error error -> Alcotest.failf "block number: %a" Wei.Error.pp error
        in
        let _ =
          raw transport "eth_sendTransaction"
            [
              `Assoc
                [
                  ("from", `String account);
                  ("to", `String (Address.to_hex log_contract));
                  ("gas", `String "0x186a0");
                ];
            ]
        in
        let filter =
          Log.filter ~from_block:(Block.Number before) ~address:[ log_contract ]
            ()
        in
        match Wei_eio.Provider.request provider (Rpc.Logs filter) with
        | Error error -> Alcotest.failf "logs: %a" Wei.Error.pp error
        | Ok logs ->
            Alcotest.(check int) "one log" 1 (List.length logs);
            Alcotest.(check bool)
              "log address" true
              (Address.equal (List.hd logs).Log.address log_contract)
      in
      Alcotest.run "wei_eio_anvil"
        [
          ( "anvil",
            [
              Alcotest.test_case "chain" `Quick test_chain;
              Alcotest.test_case "balance" `Quick test_balance;
              Alcotest.test_case "token balance" `Quick test_token_balance;
              Alcotest.test_case "token transfer" `Quick test_token_transfer;
              Alcotest.test_case "token filter" `Quick test_token_filter;
              Alcotest.test_case "token revert" `Quick test_token_revert;
              Alcotest.test_case "fee history" `Quick test_fee_history;
              Alcotest.test_case "contract call" `Quick test_contract_call;
              Alcotest.test_case "multicall" `Quick test_multicall;
              Alcotest.test_case "aggregate3Value" `Quick test_aggregate3_value;
              Alcotest.test_case "block reads" `Quick test_block_reads;
              Alcotest.test_case "receipt" `Quick test_receipt;
              Alcotest.test_case "logs" `Quick test_logs;
            ] );
        ]

let () =
  match (Sys.getenv_opt "WEI_ANVIL_URL", find_anvil ()) with
  | Some url, _ ->
      Eio_main.run @@ fun env ->
      let transport =
        Wei_eio.Transport.http ~net:env#net ~clock:env#clock (Uri.of_string url)
      in
      run_suite ~clock:env#clock ~transport
  | None, None ->
      print_endline
        "anvil was not found and WEI_ANVIL_URL is not set; skipping the Anvil \
         differential suite"
  | None, Some bin ->
      let port = find_free_port () in
      let args =
        [|
          bin;
          "--host";
          "127.0.0.1";
          "--port";
          string_of_int port;
          "--chain-id";
          "31337";
          "--silent";
        |]
      in
      let dev_null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
      let pid = Unix.create_process bin args Unix.stdin dev_null dev_null in
      Unix.close dev_null;
      Fun.protect
        ~finally:(fun () ->
          (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
          ignore (Unix.waitpid [] pid))
        (fun () ->
          wait_for_port port;
          Eio_main.run @@ fun env ->
          let transport =
            Wei_eio.Transport.http ~net:env#net ~clock:env#clock
              (Uri.of_string (Printf.sprintf "http://127.0.0.1:%d/" port))
          in
          run_suite ~clock:env#clock ~transport)
