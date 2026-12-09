let multicall_runtime () =
  let relative = Filename.concat "fixtures" "multicall3_runtime.hex" in
  let path =
    if Sys.file_exists relative then relative
    else Filename.concat "packages/wei_eio/test" relative
  in
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () ->
      String.trim (really_input_string channel (in_channel_length channel)))

let account = "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"

let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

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

let run_suite ~clock ~transport =
  match Wei_eio.Provider.create ~chain_id:(Z.of_int 31337) transport with
  | Error error -> Alcotest.failf "provider: %a" Wei.Error.pp error
  | Ok provider ->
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
            Alcotest.(check string)
              "balance" "10000000000000000000000" (U256.to_string balance)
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
        let transaction_hash =
          raw transport "eth_sendTransaction"
            [
              `Assoc
                [
                  ("from", `String account);
                  ("to", `String (Address.to_hex log_contract));
                  ("gas", `String "0x186a0");
                ];
            ]
          |> string_result |> hash
        in
        (match
           Wei_eio.Provider.wait_for_receipt ~clock ~poll_interval_s:0.05
             provider transaction_hash
         with
        | Error error ->
            Alcotest.failf "log transaction receipt: %a" Wei.Error.pp error
        | Ok _ -> ());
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
