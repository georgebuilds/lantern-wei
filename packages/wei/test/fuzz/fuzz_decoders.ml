(* Nightly mutational fuzzing for the public decoders.

   The job has a fixed CPU-time budget and a reproducible seed. It prints both
   at the end, together with the number of inputs tried. When a decoder raises,
   the failing decoder name, the hexadecimal input, and a backtrace are printed
   and the process exits with status 1.

   This is a smoke fuzzer, not a coverage-guided one. It feeds both a small
   corpus of valid encodings and randomly mutated variants, which is enough to
   catch accidental exceptions, hangs in bounded loops, and non-canonical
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

let seed = env_int "WEI_FUZZ_SEED" 0
let seconds = env_float "WEI_FUZZ_SECONDS" 60.0
let random = Random.State.make [| seed |]

let random_string maximum =
  let length = Random.State.int random (maximum + 1) in
  String.init length (fun _ -> Char.chr (Random.State.int random 256))

let random_hex_string maximum =
  let length = Random.State.int random (maximum + 1) in
  let digits = "0123456789abcdef" in
  "0x"
  ^ String.init length (fun _ ->
      digits.[Random.State.int random (String.length digits)])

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
  ]

let mutation input =
  let length = String.length input in
  let pick maximum = Random.State.int random maximum in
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
  let rounds = 1 + Random.State.int random 3 in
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

let decoders =
  [
    ("hex.decode", fun input -> ignore (Wei.Hex.decode input));
    ("hex.decode_quantity", fun input -> ignore (Wei.Hex.decode_quantity input));
    ("address.of_string", fun input -> ignore (Wei.Address.of_string input));
    ("hash.of_hex", fun input -> ignore (Wei.Hash.of_hex input));
    ("u256.of_string", fun input -> ignore (Wei.U256.of_string input));
    ("u256.of_be_bytes", fun input -> ignore (Wei.U256.of_be_bytes input));
    ("i256.of_string", fun input -> ignore (Wei.I256.of_string input));
    ("i256.of_be_bytes", fun input -> ignore (Wei.I256.of_be_bytes input));
    ("units.parse", fun input -> ignore (Wei.Units.parse input));
    ("rlp.decode", check_canonical_rlp);
    ("abi.uint256", fun input -> ignore (Wei.Abi.decode Wei.Abi.uint256 input));
    ("abi.string", fun input -> ignore (Wei.Abi.decode Wei.Abi.string input));
    ( "abi.array.uint256",
      fun input -> ignore (Wei.Abi.decode (Wei.Abi.Array Wei.Abi.uint256) input)
    );
    ( "abi.tuple",
      fun input ->
        ignore
          (Wei.Abi.decode (Wei.Abi.tuple2 Wei.Abi.string Wei.Abi.uint256) input)
    );
    ("abi_json.of_string", fun input -> ignore (Wei.Abi_json.of_string input));
    ("transaction.decode", fun input -> ignore (Wei.Transaction.decode input));
    ( "typed_data.of_string",
      fun input -> ignore (Wei.Typed_data.of_string input) );
    ("siwe.parse", fun input -> ignore (Wei.Siwe.parse input));
    ("signature.of_der", fun input -> ignore (Wei.Signature.of_der input));
    ( "signature.of_compact",
      fun input -> ignore (Wei.Signature.of_compact input) );
    ( "signature.public_key_of_bytes",
      fun input -> ignore (Wei.Signature.public_key_of_bytes input) );
    ( "signature.secret_key_of_hex",
      fun input -> ignore (Wei.Signature.secret_key_of_hex input) );
  ]

let input_for_iteration () =
  match Random.State.int random 3 with
  | 0 -> random_string 96
  | 1 -> random_hex_string 128
  | _ -> mutate (List.nth corpus (Random.State.int random (List.length corpus)))

let () =
  Printexc.record_backtrace true;
  let started = Sys.time () in
  let deadline = started +. seconds in
  let iterations = ref 0 in
  (try
     while Sys.time () < deadline do
       let name, decoder =
         List.nth decoders (Random.State.int random (List.length decoders))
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
