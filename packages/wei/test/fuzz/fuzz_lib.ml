(* Shared mutational fuzzing harness for the public decoders.

   The job has a fixed CPU-time budget and a reproducible seed. It prints both
   at the end, together with the number of inputs tried. When a decoder raises,
   the failing decoder name, the hexadecimal input, and a backtrace are printed
   and the process exits with status 1.

   This is a smoke fuzzer, not a coverage-guided one. It feeds both a corpus of
   valid encodings and randomly mutated variants, which is enough to catch
   accidental exceptions, hangs in bounded loops, and non-canonical
   re-encoding. *)

let env_int name default =
  match Sys.getenv_opt name with
  | None -> default
  | Some text -> (
      match int_of_string_opt (String.trim text) with
      | Some value -> value
      | None -> failwith (name ^ " must be an integer"))

let env_float name default =
  match Sys.getenv_opt name with
  | None -> default
  | Some text -> (
      match float_of_string_opt (String.trim text) with
      | Some value -> value
      | None -> failwith (name ^ " must be a number"))

let random = ref (Random.State.make [| 0 |])

let random_string maximum =
  let length = Random.State.int !random (maximum + 1) in
  String.init length (fun _ -> Char.chr (Random.State.int !random 256))

let random_hex_string maximum =
  let length = Random.State.int !random (maximum + 1) in
  let digits = "0123456789abcdef" in
  "0x"
  ^ String.init length (fun _ ->
      digits.[Random.State.int !random (String.length digits)])

let rec random_json depth =
  let pick maximum = Random.State.int !random maximum in
  let branch = if depth <= 0 then pick 4 else pick 8 in
  match branch with
  | 0 -> `Null
  | 1 -> `Bool (pick 2 = 0)
  | 2 -> `Int (pick 2001 - 1000)
  | 3 -> `String (random_string 24)
  | 4 -> `Float (float_of_int (pick 2001 - 1000) /. 7.0)
  | 5 -> `List (List.init (pick 5) (fun _ -> random_json (depth - 1)))
  | 6 ->
      `Assoc
        (List.init (pick 5) (fun _ ->
             (random_string 12, random_json (depth - 1))))
  | _ -> `Intlit (string_of_int (pick 1000000))

let json_of_input input =
  try Some (Yojson.Safe.from_string input) with _ -> None

let with_json decoder input =
  match json_of_input input with None -> () | Some json -> decoder json

let read_optional_file paths =
  match List.find_opt Sys.file_exists paths with
  | None -> None
  | Some path ->
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in channel)
        (fun () ->
          Some (really_input_string channel (in_channel_length channel)))

let fixture_corpus =
  [
    read_optional_file
      [
        "../fixtures/rpc/block.json";
        "packages/wei/test/fixtures/rpc/block.json";
      ];
    read_optional_file
      [
        "../fixtures/rpc/logs.json"; "packages/wei/test/fixtures/rpc/logs.json";
      ];
    read_optional_file
      [
        "../fixtures/rpc/receipt.json";
        "packages/wei/test/fixtures/rpc/receipt.json";
      ];
    read_optional_file
      [
        "../fixtures/rpc/transaction.json";
        "packages/wei/test/fixtures/rpc/transaction.json";
      ];
    read_optional_file
      [
        "../fixtures/keystoretests/basic_tests.json";
        "packages/wei/test/fixtures/keystoretests/basic_tests.json";
      ];
    read_optional_file
      [
        "../fixtures/transactiontests/ttEIP1559/maxFeePerGas32BytesValue.json";
        "packages/wei/test/fixtures/transactiontests/ttEIP1559/maxFeePerGas32BytesValue.json";
      ];
  ]
  |> List.filter_map Fun.id

let corpus =
  [
    "";
    "0x";
    "0x00";
    "0x7f";
    "0x80";
    "0xc0";
    "0xc1c0";
    "0xf800";
    "0x000102030405060708090a0b0c0d0e0f";
    "0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff";
    "0x0000000000000000000000000000000000000000000000000000000000000001";
    {|{"jsonrpc":"2.0","id":1,"error":{"code":3,"message":"execution reverted","data":"0x"}}|};
    {|{"jsonrpc":"2.0","id":1,"error":{"code":-32000,"message":"not canonical","data":{"data":"0x00ab"}}}|};
    {|{"jsonrpc":"2.0","id":1,"result":"0x0000000000000000000000000000000000000000000000000000000000000001"}|};
    {|{"jsonrpc":"2.0","id":1,"result":"0x01"}|};
    "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23";
    "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed";
    "1.5";
    "1e18";
    "0";
    "115792089237316195423570985008687907853269984665640564039457584007913129639935";
    {|[{"type":"function","name":"transfer","stateMutability":"nonpayable","inputs":[{"name":"to","type":"address"},{"name":"value","type":"uint256"}],"outputs":[{"name":"","type":"bool"}]}]|};
    {|[{"type":"function","name":"f","inputs":[{"name":"v","type":"tuple","components":[{"name":"a","type":"uint8"}]}],"outputs":[]}]|};
    "0xf86507843b9aca0082520894000000000000000000000000000000000000dead823039801ca08422f279378cea514ca974a55fdf9332c18b11c1e991a181b77f8815dd675670a07e9461ea42553cd6f211818b1d7a006a05b755f65774f44ec6992a4f5e32be8e";
    {|{"types":{"EIP712Domain":[{"name":"name","type":"string"},{"name":"chainId","type":"uint256"}],"Mail":[{"name":"contents","type":"string"}]},"primaryType":"Mail","domain":{"name":"x","chainId":1},"message":{"contents":"hello"}}|};
    {|example.com wants you to sign in with your Ethereum account:
0x2c7536E3605D9C16a7a3D7b1898e529396a65c23


URI: https://example.com/login
Version: 1
Chain ID: 1
Nonce: abcdefgh
Issued At: 2026-01-02T03:04:05Z|};
    {|{"version":3,"id":"00000000-0000-0000-0000-000000000000","address":"2c7536e3605d9c16a7a3d7b1898e529396a65c23","crypto":{"cipher":"aes-128-ctr","ciphertext":"00","cipherparams":{"iv":"00000000000000000000000000000000"},"kdf":"scrypt","kdfparams":{"dklen":32,"n":2,"p":1,"r":8,"salt":"00000000000000000000000000000000"},"mac":"0000000000000000000000000000000000000000000000000000000000000000"}}|};
  ]
  @ fixture_corpus

let mutation input =
  let length = String.length input in
  let pick maximum = Random.State.int !random maximum in
  let replace index character =
    let bytes = Bytes.of_string input in
    Bytes.set bytes (index mod max 1 length) character;
    Bytes.unsafe_to_string bytes
  in
  match pick 8 with
  | 0 -> if length = 0 then input else String.sub input 0 (pick length)
  | 1 ->
      if length = 0 then input else replace (pick length) (Char.chr (pick 256))
  | 2 ->
      let position = if length = 0 then 0 else pick (length + 1) in
      String.sub input 0 position
      ^ String.make 1 (Char.chr (pick 256))
      ^ String.sub input position (length - position)
  | 3 ->
      if length = 0 then input
      else
        let position = pick length in
        String.sub input 0 position
        ^ String.sub input (position + 1) (length - position - 1)
  | 4 -> input ^ random_string 8
  | 5 ->
      if length = 0 then input
      else
        let position = pick length in
        let count = 1 + pick (length - position) in
        String.sub input 0 position
        ^ String.sub input position count
        ^ String.sub input position (length - position)
  | 6 ->
      if length = 0 then input
      else
        let position = pick length in
        let character = input.[position] in
        replace position (Char.chr (Char.code character lxor (1 lsl pick 8)))
  | _ -> random_string 32

let mutate input =
  let rounds = 1 + Random.State.int !random 3 in
  let rec loop rounds input =
    if rounds = 0 then input else loop (rounds - 1) (mutation input)
  in
  loop rounds input

let check_canonical_rlp input =
  match Wei.Rlp.decode input with
  | Error _ -> ()
  | Ok value ->
      let reencoded = Wei.Rlp.encode value in
      if not (String.equal reencoded input) then
        failwith
          (Printf.sprintf
             "RLP decoder accepted non-canonical input %s (re-encodes to %s)"
             (Wei.Hex.encode input) (Wei.Hex.encode reencoded))

let sample_log_filter = Wei.Log.filter ~address:[ Wei.Address.zero ] ()

let sample_call : ([ `View ], Wei.U256.t) Wei.Call.t =
  Wei.Call.make ~target:Wei.Multicall.address ~name:"getChainId"
    ~selector:(Wei.Abi.selector_hex "getChainId" Wei.Abi.[])
    ~encode:(fun () -> Ok (Wei.Abi.selector_hex "getChainId" Wei.Abi.[]))
    ~decode:(Wei.Abi.decode Wei.Abi.uint256)

let sample_multicall : Wei.U256.t Wei.Multicall.t =
  Wei.Multicall.call ~target:Wei.Multicall.address ~name:"getChainId"
    ~returns:Wei.Abi.uint256
    Wei.Abi.[]
    Fun.id

let sample_rpc_call = Wei.Rpc.Call.make ~to_:Wei.Address.zero ~data:"" ()

let sample_state_block =
  Wei.Rpc.State_block.by_hash ~require_canonical:true Wei.Hash.zero

let topics_of_input input =
  let rec chunks offset acc =
    if offset + 32 > String.length input then List.rev acc
    else
      match Wei.Hash.of_bytes (String.sub input offset 32) with
      | Ok hash -> chunks (offset + 32) (hash :: acc)
      | Error _ -> List.rev acc
  in
  chunks 0 []

let sample_record : (string * Wei.U256.t) Wei.Abi.ty =
  Wei.Abi.record "Pair"
    (Wei.Abi.Cons
       ( Wei.Abi.field "text" Wei.Abi.string (fun (text, _) -> text),
         Wei.Abi.Cons
           ( Wei.Abi.field "value" Wei.Abi.uint256 (fun (_, value) -> value),
             Wei.Abi.Nil ) ))
    (fun text value -> (text, value))

let decoders =
  [
    ("hex.decode", fun input -> ignore (Wei.Hex.decode input));
    ("hex.decode_quantity", fun input -> ignore (Wei.Hex.decode_quantity input));
    ("address.of_string", fun input -> ignore (Wei.Address.of_string input));
    ("address.of_bytes", fun input -> ignore (Wei.Address.of_bytes input));
    ("hash.of_hex", fun input -> ignore (Wei.Hash.of_hex input));
    ("hash.of_bytes", fun input -> ignore (Wei.Hash.of_bytes input));
    ("u256.of_string", fun input -> ignore (Wei.U256.of_string input));
    ("u256.of_be_bytes", fun input -> ignore (Wei.U256.of_be_bytes input));
    ("i256.of_string", fun input -> ignore (Wei.I256.of_string input));
    ("i256.of_be_bytes", fun input -> ignore (Wei.I256.of_be_bytes input));
    ("units.parse", fun input -> ignore (Wei.Units.parse input));
    ("units.parse_ether", fun input -> ignore (Wei.Units.parse_ether input));
    ("units.parse_gwei", fun input -> ignore (Wei.Units.parse_gwei input));
    ("rlp.decode", check_canonical_rlp);
    ("abi.uint256", fun input -> ignore (Wei.Abi.decode Wei.Abi.uint256 input));
    ("abi.address", fun input -> ignore (Wei.Abi.decode Wei.Abi.address input));
    ("abi.bool", fun input -> ignore (Wei.Abi.decode Wei.Abi.bool input));
    ("abi.bytes", fun input -> ignore (Wei.Abi.decode Wei.Abi.bytes input));
    ("abi.string", fun input -> ignore (Wei.Abi.decode Wei.Abi.string input));
    ( "abi.array.uint256",
      fun input -> ignore (Wei.Abi.decode (Wei.Abi.Array Wei.Abi.uint256) input)
    );
    ( "abi.tuple",
      fun input ->
        ignore
          (Wei.Abi.decode (Wei.Abi.tuple2 Wei.Abi.string Wei.Abi.uint256) input)
    );
    ( "abi.decode_tuple",
      fun input -> ignore (Wei.Abi.decode_tuple sample_record input) );
    ("abi.decode_revert", fun input -> ignore (Wei.Abi.decode_revert input));
    ("abi_json.of_string", fun input -> ignore (Wei.Abi_json.of_string input));
    ( "abi_json.of_json",
      fun input ->
        with_json (fun json -> ignore (Wei.Abi_json.of_json json)) input );
    ("transaction.decode", fun input -> ignore (Wei.Transaction.decode input));
    ( "typed_data.of_string",
      fun input -> ignore (Wei.Typed_data.of_string input) );
    ( "typed_data.of_json",
      fun input ->
        with_json (fun json -> ignore (Wei.Typed_data.of_json json)) input );
    ("siwe.parse", fun input -> ignore (Wei.Siwe.parse input));
    ("signature.of_der", fun input -> ignore (Wei.Signature.of_der input));
    ("signature.of_bytes", fun input -> ignore (Wei.Signature.of_bytes input));
    ( "signature.of_compact",
      fun input -> ignore (Wei.Signature.of_compact input) );
    ( "signature.public_key_of_bytes",
      fun input -> ignore (Wei.Signature.public_key_of_bytes input) );
    ( "signature.secret_key_of_hex",
      fun input -> ignore (Wei.Signature.secret_key_of_hex input) );
    ( "signature.secret_key_of_bytes",
      fun input -> ignore (Wei.Signature.secret_key_of_bytes input) );
    ("local_signer.of_hex", fun input -> ignore (Wei.Local_signer.of_hex input));
    ( "local_signer.of_bytes",
      fun input -> ignore (Wei.Local_signer.of_bytes input) );
    ( "keystore.of_string",
      fun input -> ignore (Wei_keystore.Keystore.of_string input) );
    ("block.decode_tag", fun input -> ignore (Wei.Block.decode_tag input));
    ( "block.header_of_json",
      fun input ->
        with_json (fun json -> ignore (Wei.Block.header_of_json json)) input );
    ( "block.of_json",
      fun input -> with_json (fun json -> ignore (Wei.Block.of_json json)) input
    );
    ( "log.of_json",
      fun input -> with_json (fun json -> ignore (Wei.Log.of_json json)) input
    );
    ( "log.decode_topic",
      fun input ->
        with_json (fun json -> ignore (Wei.Log.decode_topic json)) input );
    ( "receipt.of_json",
      fun input ->
        with_json (fun json -> ignore (Wei.Receipt.of_json json)) input );
    ( "rpc.transaction.of_json",
      fun input ->
        with_json (fun json -> ignore (Wei.Rpc.Transaction.of_json json)) input
    );
    ( "rpc.fee_history.of_json",
      fun input ->
        with_json (fun json -> ignore (Wei.Rpc.Fee_history.of_json json)) input
    );
    ( "rpc.balance",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode
                 (Wei.Rpc.Balance
                    { address = Wei.Address.zero; block = Wei.Block.Latest })
                 json))
          input );
    ( "rpc.call",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode
                 (Wei.Rpc.Call
                    { call = sample_rpc_call; block = Wei.Block.Latest })
                 json))
          input );
    ( "rpc.transaction_by_hash",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode (Wei.Rpc.Transaction_by_hash Wei.Hash.zero) json))
          input );
    ( "rpc.receipt_by_hash",
      fun input ->
        with_json
          (fun json ->
            ignore (Wei.Rpc.decode (Wei.Rpc.Receipt_by_hash Wei.Hash.zero) json))
          input );
    ( "rpc.logs",
      fun input ->
        with_json
          (fun json ->
            ignore (Wei.Rpc.decode (Wei.Rpc.Logs sample_log_filter) json))
          input );
    ( "rpc.block_by_number",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode
                 (Wei.Rpc.Block_by_number { number = Wei.Block.Latest })
                 json))
          input );
    ( "rpc.fee_history",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode
                 (Wei.Rpc.Fee_history
                    {
                      block_count = Z.one;
                      newest_block = Wei.Block.Latest;
                      reward_percentiles = [ 0.5 ];
                    })
                 json))
          input );
    ( "rpc.decode_response",
      fun input ->
        with_json
          (fun json ->
            ignore (Wei.Rpc.decode_response ~id:1 Wei.Rpc.Block_number json))
          input );
    ( "rpc.pinned_call",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode_state_response ~id:1 ~block:sample_state_block
                 (Wei.Rpc.Read_call sample_rpc_call) json))
          input );
    ( "rpc.storage_word",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Rpc.decode_state_response ~id:1 ~block:sample_state_block
                 (Wei.Rpc.Read_storage
                    { address = Wei.Address.zero; slot = Wei.U256.zero })
                 json))
          input );
    ( "subscription.notification",
      fun input ->
        with_json
          (fun json ->
            ignore
              (Wei.Subscription.notification_of_json Wei.Subscription.New_heads
                 json))
          input );
    ( "event.decode_data",
      fun input -> ignore (Wei.Event.decode_data Wei.Abi.uint256 input) );
    ( "event.decode_data_tuple",
      fun input -> ignore (Wei.Event.decode_data_tuple sample_record input) );
    ( "event.check_empty_data",
      fun input -> ignore (Wei.Event.check_empty_data input) );
    ( "event.indexed_value",
      fun input ->
        ignore
          (Wei.Event.indexed_value Wei.Abi.uint256 ~index:0
             (topics_of_input input)) );
    ( "event.indexed_hash",
      fun input ->
        ignore (Wei.Event.indexed_hash ~index:0 (topics_of_input input)) );
    ("call.decode", fun input -> ignore (Wei.Call.decode sample_call input));
    ( "multicall.decode",
      fun input -> ignore (Wei.Multicall.decode sample_multicall input) );
    ( "multicall.outcomes",
      fun input -> ignore (Wei.Multicall.outcomes sample_multicall input) );
  ]

let input_for_iteration () =
  match Random.State.int !random 4 with
  | 0 -> random_string 96
  | 1 -> random_hex_string 128
  | 2 ->
      mutate (List.nth corpus (Random.State.int !random (List.length corpus)))
  | _ -> Yojson.Safe.to_string (random_json 3)

let run ~seed ~seconds =
  Printexc.record_backtrace true;
  random := Random.State.make [| seed |];
  let started = Sys.time () in
  let deadline = started +. seconds in
  let iterations = ref 0 in
  (try
     while Sys.time () < deadline do
       let name, decoder =
         List.nth decoders (Random.State.int !random (List.length decoders))
       in
       let input = input_for_iteration () in
       (try decoder input
        with error ->
          Printf.eprintf "fuzz failure: decoder=%s seed=%d input=%s\n%s\n%!"
            name seed (Wei.Hex.encode input) (Printexc.to_string error);
          Printexc.print_backtrace stderr;
          exit 1);
       incr iterations
     done
   with error ->
     Printf.eprintf "fuzz harness failure: %s\n%!" (Printexc.to_string error);
     Printexc.print_backtrace stderr;
     exit 1);
  Printf.printf
    "fuzz: seed=%d decoders=%d iterations=%d elapsed=%.2fs budget=%.2fs\n%!"
    seed (List.length decoders) !iterations
    (Sys.time () -. started)
    seconds
