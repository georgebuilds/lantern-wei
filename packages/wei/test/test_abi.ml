let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let i256 text =
  match I256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid I256 %s" text

let i256_of_z value =
  match I256.of_z value with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid I256 %s" (Z.to_string value)

type point = { px : U256.t; py : U256.t }

let address text =
  match Address.of_string text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let encode_ok ty value =
  match Abi.encode ty value with
  | Ok encoded -> encoded
  | Error error ->
      Alcotest.failf "encode %s failed: %a" (Abi.type_string ty) Abi.pp_error
        error

let decode_ok ty input =
  match Abi.decode ty input with
  | Ok value -> value
  | Error error ->
      Alcotest.failf "decode %s failed: %a" (Abi.type_string ty) Abi.pp_error
        error

let check_hex message expected actual =
  Alcotest.(check string) message expected (Hex.encode actual)

let test_type_strings () =
  let check expected ty =
    Alcotest.(check string) expected expected (Abi.type_string ty)
  in
  check "address" Abi.address;
  check "bool" Abi.bool;
  check "uint256" Abi.uint256;
  check "int8" (Abi.Int 8);
  check "uint48" (Abi.Uint_small 48);
  check "bytes10" (Abi.Fixed_bytes 10);
  check "bytes" Abi.bytes;
  check "string" Abi.string;
  check "uint8[]" (Abi.Array (Abi.Uint 8));
  check "uint256[3]" (Abi.Fixed_array (3, Abi.uint256));
  check "(address,uint256)" (Abi.tuple2 Abi.address Abi.uint256);
  Alcotest.(check string)
    "pp_ty" "uint256"
    (Format.asprintf "%a" Abi.pp_ty Abi.uint256);
  check "uint8[3][]" (Abi.Array (Abi.Fixed_array (3, Abi.Uint 8)));
  let point =
    Abi.record "Point"
      (Abi.Cons
         ( Abi.field "x" Abi.uint256 (fun value -> value.px),
           Abi.Cons (Abi.field "y" Abi.uint256 (fun value -> value.py), Abi.Nil)
         ))
      (fun px py -> { px; py })
  in
  Alcotest.(check string)
    "record type" "(uint256,uint256)" (Abi.type_string point);
  Alcotest.(check (option string))
    "record name" (Some "Point") (Abi.record_name point)

let test_signatures () =
  let check name params expected_selector expected_signature =
    Alcotest.(check string)
      (name ^ " signature") expected_signature
      (Abi.signature name params);
    Alcotest.(check string)
      (name ^ " selector") expected_selector
      (Abi.selector_hex name params)
  in
  check "transfer"
    Abi.[ address; uint256 ]
    "0xa9059cbb" "transfer(address,uint256)";
  check "balanceOf" Abi.[ address ] "0x70a08231" "balanceOf(address)";
  Alcotest.(check string)
    "error selector" "0x08c379a0"
    (Hex.encode Abi.error_selector);
  Alcotest.(check string)
    "panic selector" "0x4e487b71"
    (Hex.encode Abi.panic_selector)

let test_abi_tests_vectors () =
  let expected text =
    "0x" ^ String.concat "" (String.split_on_char '\n' text)
  in
  Alcotest.(check string)
    "SingleInteger"
    (expected Abi_vectors.single_integer)
    (Hex.encode (encode_ok Abi.uint256 (u256 "98127491")));
  Alcotest.(check string)
    "IntegerAndAddress"
    (expected Abi_vectors.integer_and_address)
    (Hex.encode
       (Abi.encode_args
          Abi.[ uint256; address ]
          (u256 "324124")
          (address "0xcd2a3d9f938e13cd947ec05abc7fe734df8dd826")
       |> Result.get_ok));
  Alcotest.(check string)
    "GithubWikiTest"
    (expected Abi_vectors.github_wiki)
    (Hex.encode
       (Abi.encode_args
          Abi.[ uint256; Array (Uint 32); Fixed_bytes 10; Bytes ]
          (u256 "291")
          [ u256 "1110"; u256 "1929" ]
          "1234567890" "Hello, world!"
       |> Result.get_ok))

let test_roundtrip_examples () =
  let point_ty =
    Abi.record "Point"
      (Abi.Cons
         ( Abi.field "x" Abi.uint256 (fun (x, _, _) -> x),
           Abi.Cons
             ( Abi.field "y" Abi.uint256 (fun (_, y, _) -> y),
               Abi.Cons
                 ( Abi.field "label" Abi.string (fun (_, _, label) -> label),
                   Abi.Nil ) ) ))
      (fun x y label -> (x, y, label))
  in
  let point = (u256 "1", u256 "2", "origin") in
  let encoded = encode_ok point_ty point in
  Alcotest.(check int) "word aligned" 0 (String.length encoded mod 32);
  let decoded = decode_ok point_ty encoded in
  Alcotest.(check bool)
    "point roundtrip" true
    (String.equal encoded (encode_ok point_ty decoded));
  let nested = Abi.Array (Abi.Array (Abi.Fixed_array (2, Abi.Uint_small 8))) in
  let value = [ [ [ 1; 2 ]; [ 3; 4 ] ]; [] ] in
  Alcotest.(check bool)
    "nested roundtrip" true
    (String.equal (encode_ok nested value)
       (encode_ok nested (decode_ok nested (encode_ok nested value))))

let test_strict_decoding () =
  let check_error ty input expected =
    match Abi.decode ty input with
    | Error error ->
        Alcotest.(check bool)
          "error" true
          (error = expected
          ||
          match (error, expected) with
          | Abi.Integer_out_of_range _, Abi.Integer_out_of_range _ -> true
          | _ -> false)
    | Ok _ -> Alcotest.fail "malformed ABI value was accepted"
  in
  let word value = U256.to_be_bytes value in
  check_error (Abi.Uint 8)
    (word (u256 "256"))
    (Abi.Integer_out_of_range { bits = 8; value = "256" });
  check_error (Abi.Int 8)
    (word (u256 "128"))
    (Abi.Integer_out_of_range { bits = 8; value = "128" });
  check_error Abi.bool (word (u256 "2")) Abi.Invalid_bool;
  check_error Abi.address
    ("\001" ^ String.make 31 '\000')
    (Abi.Non_canonical_padding 0);
  let string_encoding = encode_ok Abi.string "abc" in
  let bad_padding = Bytes.of_string string_encoding in
  Bytes.set bad_padding 67 '\001';
  check_error Abi.string
    (Bytes.unsafe_to_string bad_padding)
    (Abi.Non_canonical_padding 67);
  let tuple = Abi.tuple2 Abi.string Abi.uint256 in
  let tuple_encoding = encode_ok tuple ("abc", u256 "7") in
  let bad_offset = Bytes.of_string tuple_encoding in
  Bytes.set bad_offset 31 '\096';
  check_error tuple
    (Bytes.unsafe_to_string bad_offset)
    (Abi.Non_canonical_offset 0);
  let misaligned = Bytes.of_string tuple_encoding in
  Bytes.set misaligned 31 '\033';
  check_error tuple (Bytes.unsafe_to_string misaligned) (Abi.Invalid_offset 0);
  check_error Abi.uint256
    (U256.to_be_bytes U256.one ^ String.make 32 '\000')
    (Abi.Trailing_bytes 32);
  let huge =
    U256.to_be_bytes (U256.of_int 32 |> Result.get_ok)
    ^ word (u256 "2000000")
    ^ String.make 32 '\000'
  in
  check_error (Abi.Array Abi.uint256) huge Abi.Too_many_items;
  let nested = Abi.Array (Abi.Array Abi.uint256) in
  let nested_encoding = encode_ok nested [ [ u256 "1" ] ] in
  (match
     Abi.decode
       ~limits:{ Abi.default_limits with max_depth = 1 }
       nested nested_encoding
   with
  | Error Abi.Too_deep -> ()
  | _ -> Alcotest.fail "deep nesting was accepted");
  (match
     Abi.decode
       ~limits:{ Abi.default_limits with max_input_bytes = 4 }
       Abi.uint256 (word U256.one)
   with
  | Error Abi.Too_large -> ()
  | _ -> Alcotest.fail "oversized input was accepted");
  match
    Abi.decode ~limits:{ Abi.default_limits with max_depth = -1 } Abi.bool ""
  with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "negative limit was accepted"

let test_encoding_errors () =
  let check expected thunk =
    match thunk () with
    | Error error -> Alcotest.(check bool) "error" true (error = expected)
    | Ok _ -> Alcotest.fail "invalid value was encoded"
  in
  check (Abi.Invalid_bits 7) (fun () -> Abi.encode (Abi.Uint 7) U256.zero);
  check
    (Abi.Integer_out_of_range { bits = 8; value = "300" })
    (fun () -> Abi.encode (Abi.Uint_small 8) 300);
  check (Abi.Invalid_fixed_bytes 33) (fun () ->
      Abi.encode (Abi.Fixed_bytes 33) "");
  check
    (Abi.Wrong_fixed_bytes_length { expected = 4; actual = 3 })
    (fun () -> Abi.encode (Abi.Fixed_bytes 4) "abc");
  check
    (Abi.Wrong_array_length { expected = 2; actual = 1 })
    (fun () -> Abi.encode (Abi.Fixed_array (2, Abi.Uint 8)) [ u256 "1" ]);
  check (Abi.Invalid_bits 7) (fun () -> Abi.encode (Abi.Array (Abi.Uint 7)) []);
  let empty = encode_ok (Abi.Array Abi.uint256) [] in
  match Abi.decode (Abi.Array (Abi.Uint 7)) empty with
  | Error (Abi.Invalid_bits 7) -> ()
  | _ -> Alcotest.fail "an invalid element witness was accepted by decode"

let test_events () =
  let transfer_topic =
    Abi.event_topic "Transfer"
      [
        Abi.event_param "from" ~indexed:true Abi.address;
        Abi.event_param "to" ~indexed:true Abi.address;
        Abi.event_param "value" ~indexed:false Abi.uint256;
      ]
  in
  Alcotest.(check string)
    "Transfer topic"
    "0xddf252ad1be2c89b69c2b068fc378daa952ba7f163c4a11628f55a4df523b3ef"
    (Hash.to_hex transfer_topic);
  let owner = address "0xcd2a3d9f938e13cd947ec05abc7fe734df8dd826" in
  let topic = Abi.indexed_topic Abi.address owner |> Result.get_ok in
  Alcotest.(check string)
    "indexed address"
    "0x000000000000000000000000cd2a3d9f938e13cd947ec05abc7fe734df8dd826"
    (Hash.to_hex topic);
  let text = "Hello, world!" in
  (* Exact Solidity 0.8.39 indexed event topic hashes (keccak256 of raw bytes
     for string/bytes, and keccak256 of in-place padded elements for arrays and
     structs). *)
  Alcotest.(check string)
    "indexed string"
    "0xb6e16d27ac5ab427a7f68900ac5559ce272dc6c37c82b3e052246c82244c50e4"
    (Abi.indexed_topic Abi.string text |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed bytes"
    "0xf1885eda54b7a053318cd41e2093220dab15d65381b1157a3633a83bfd5c9239"
    (Abi.indexed_topic Abi.bytes "\x01\x02\x03" |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed uint256[]"
    "0xe90b7bceb6e7df5418fb78d8ee546e97c83a08bbccc01a0644d599ccd2a7c2e0"
    (Abi.indexed_topic (Abi.Array Abi.uint256) [ U256.one; u256 "2" ]
    |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed uint8[2]"
    "0xe90b7bceb6e7df5418fb78d8ee546e97c83a08bbccc01a0644d599ccd2a7c2e0"
    (Abi.indexed_topic (Abi.Fixed_array (2, Abi.Uint_small 8)) [ 1; 2 ]
    |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed string[]"
    "0x6a5ed7b6fd2ec5d4de0694124086789da213c1211a5ceb81dc386eedb53b36fd"
    (Abi.indexed_topic (Abi.Array Abi.string) [ "hi"; "yo" ]
    |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed empty array"
    "0xc5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470"
    (Abi.indexed_topic (Abi.Array Abi.uint256) []
    |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed int8[]"
    "0x38b5b2ceac7637132d27514ffcf440b705287635075af7b8bd5adcaa6a4cc5bb"
    (Abi.indexed_topic (Abi.Array (Abi.Int_small 8)) [ -1; 2 ]
    |> Result.get_ok |> Hash.to_hex);
  let struct_ty = Abi.tuple3 Abi.uint256 Abi.string (Abi.Fixed_bytes 3) in
  Alcotest.(check string)
    "indexed struct"
    "0x912a48bc7f13aa29876eaf3cd765ca31290cf7fd4789d1f2f0b05436e6a87315"
    (Abi.indexed_topic struct_ty (u256 "42", "hi", "\xaa\xbb\xcc")
    |> Result.get_ok |> Hash.to_hex);
  let nested_ty = Abi.tuple2 struct_ty (Abi.Array (Abi.Uint_small 8)) in
  Alcotest.(check string)
    "indexed nested struct"
    "0xfdd55f7f152e0c5b478dc1cedb1e973f24ad962f4756610ff0205730df6555e5"
    (Abi.indexed_topic nested_ty ((u256 "42", "hi", "\xaa\xbb\xcc"), [ 7; 8 ])
    |> Result.get_ok |> Hash.to_hex);
  let empty_str_struct = Abi.tuple2 Abi.string Abi.uint256 in
  Alcotest.(check string)
    "indexed struct with empty string"
    "0xb10e2d527612073b26eecdfd717e6a320cf44b4afac2b0732d9fcbe2b7fa0cf6"
    (Abi.indexed_topic empty_str_struct ("", U256.one)
    |> Result.get_ok |> Hash.to_hex);
  Alcotest.(check string)
    "indexed struct with 33-byte string"
    "0x9a54e33be58544d2daacf8b7e5bb1a5d359c31f9568694192727aa161923f3c3"
    (Abi.indexed_topic empty_str_struct (String.make 33 'a', U256.one)
    |> Result.get_ok |> Hash.to_hex)

let test_reverts () =
  let check expected data =
    match (Abi.decode_revert data, expected) with
    | Abi.Reason left, Abi.Reason right ->
        Alcotest.(check string) "reason" right left
    | Abi.Panic left, Abi.Panic right ->
        Alcotest.(check bool) "panic" true (U256.equal left right)
    | Abi.Custom left, Abi.Custom right ->
        Alcotest.(check string)
          "selector"
          (Hex.encode right.selector)
          (Hex.encode left.selector);
        Alcotest.(check string)
          "data" (Hex.encode right.data) (Hex.encode left.data)
    | Abi.Empty, Abi.Empty -> ()
    | _ -> Alcotest.fail "revert classification differs"
  in
  check (Abi.Reason "insufficient balance")
    (Abi.encode_reason "insufficient balance");
  check (Abi.Panic (u256 "17")) (Abi.encode_panic (u256 "17"));
  check
    (Abi.Custom { selector = "\001\002\003\004"; data = "rest" })
    "\001\002\003\004rest";
  check Abi.Empty "";
  check
    (Abi.Custom { selector = Abi.error_selector; data = "bad" })
    (Abi.error_selector ^ "bad")

let test_encode_call () =
  let selector = Abi.selector "transfer" Abi.[ address; uint256 ] in
  let encode_transfer = Abi.encode_call ~selector Abi.[ address; uint256 ] in
  let dead = address "0x000000000000000000000000000000000000dead" in
  let beef = address "0x000000000000000000000000000000000000beef" in
  let first = encode_transfer dead (u256 "1") |> Result.get_ok in
  let second = encode_transfer beef (u256 "2") |> Result.get_ok in
  Alcotest.(check string)
    "transfer calldata"
    ("0xa9059cbb"
   ^ "000000000000000000000000000000000000000000000000000000000000dead"
   ^ "0000000000000000000000000000000000000000000000000000000000000001")
    (Hex.encode first);
  Alcotest.(check string)
    "reused partially applied encode_call produces clean calldata"
    ("0xa9059cbb"
   ^ "000000000000000000000000000000000000000000000000000000000000beef"
   ^ "0000000000000000000000000000000000000000000000000000000000000002")
    (Hex.encode second);
  let encode_to_dead = encode_transfer dead in
  let third = encode_to_dead (u256 "1") |> Result.get_ok in
  Alcotest.(check string)
    "nested partial application matches" (Hex.encode first) (Hex.encode third);
  let encode_u8 = Abi.encode_args Abi.[ Uint_small 8; uint256 ] in
  (match encode_u8 256 U256.one with
  | Error (Abi.Integer_out_of_range { bits = 8; _ }) -> ()
  | _ -> Alcotest.fail "overflow in first call should fail");
  match encode_u8 7 U256.one with
  | Ok bytes ->
      Alcotest.(check int)
        "second call recovers after error" 64 (String.length bytes)
  | Error error ->
      Alcotest.failf "reused encoder latched prior error: %a" Abi.pp_error error

let test_decode_tuple () =
  let pair =
    Abi.tuple "Pair"
      Abi.(
        Cons
          ( field "" bytes (fun (value, _) -> value),
            Cons (field "" uint256 (fun (_, count) -> count), Nil) ))
      (fun value count -> (value, count))
  in
  let data =
    Abi.encode_args Abi.[ bytes; uint256 ] "hello" (u256 "5") |> Result.get_ok
  in
  (match Abi.decode_tuple pair data with
  | Error error -> Alcotest.failf "decode_tuple: %a" Abi.pp_error error
  | Ok (value, count) ->
      Alcotest.(check string) "tuple bytes" "hello" value;
      Alcotest.(check string) "tuple uint" "5" (U256.to_string count));
  let bad_witness =
    Abi.tuple "Bad" Abi.(Cons (field "" (Array (Uint 7)) Fun.id, Nil)) Fun.id
  in
  let empty_array_data =
    Abi.encode_args Abi.[ Array uint256 ] [] |> Result.get_ok
  in
  (match Abi.decode_tuple bad_witness empty_array_data with
  | Error (Abi.Invalid_bits 7) -> ()
  | Ok _ -> Alcotest.fail "decode_tuple accepted invalid nested witness"
  | Error error ->
      Alcotest.failf "unexpected error for invalid witness: %a" Abi.pp_error
        error);
  let fixed_data =
    Abi.encode
      (Abi.Fixed_array (3, Abi.uint256))
      [ U256.one; u256 "2"; u256 "3" ]
    |> Result.get_ok
  in
  (match
     Abi.decode
       ~limits:{ Abi.default_limits with max_array_length = 2 }
       (Abi.Fixed_array (3, Abi.uint256))
       fixed_data
   with
  | Error Abi.Too_many_items -> ()
  | _ -> Alcotest.fail "Fixed_array ignored limits.max_array_length");
  let empty_record = Abi.tuple "Empty" Abi.Nil () in
  (match
     Abi.decode
       ~limits:{ Abi.default_limits with max_array_length = 2 }
       (Abi.Fixed_array (5, empty_record))
       ""
   with
  | Error Abi.Too_many_items -> ()
  | _ -> Alcotest.fail "zero-size Fixed_array ignored limits.max_array_length");
  let negative_fixed = Abi.Array (Abi.Fixed_array (-1, Abi.uint256)) in
  (match Abi.encode negative_fixed [] with
  | Error Abi.Too_many_items -> ()
  | _ -> Alcotest.fail "encode accepted negative Fixed_array length");
  (match Abi.decode negative_fixed empty_array_data with
  | Error Abi.Too_many_items -> ()
  | _ -> Alcotest.fail "decode accepted negative Fixed_array length");
  let negative_tuple =
    Abi.tuple "Neg" Abi.(Cons (field "" negative_fixed Fun.id, Nil)) Fun.id
  in
  (match Abi.decode_tuple negative_tuple empty_array_data with
  | Error Abi.Too_many_items -> ()
  | _ -> Alcotest.fail "decode_tuple accepted negative Fixed_array length");
  (match Abi.indexed_topic negative_fixed [] with
  | Error Abi.Too_many_items -> ()
  | _ -> Alcotest.fail "indexed_topic accepted negative Fixed_array length");
  Alcotest.check_raises "a non-tuple witness is rejected"
    (Invalid_argument "Abi.decode_tuple: not a record witness") (fun () ->
      ignore (Abi.decode_tuple Abi.uint256 ""))

(* Round-trip properties. *)

type packed = Pack : 'a Abi.ty * 'a -> packed

let u256_generator =
  let open QCheck.Gen in
  oneof
    [
      return U256.zero;
      return U256.one;
      return U256.max_value;
      return (U256.sub U256.max_value U256.one);
      map
        (fun bytes -> U256.of_be_bytes bytes |> Result.get_ok)
        (string_size (return 32));
      map
        (fun value -> U256.of_int value |> Result.get_ok)
        (int_range 0 1_000_000);
    ]

let small_generator bits =
  QCheck.Gen.map (fun value -> value mod (1 lsl bits)) QCheck.Gen.nat

let uint_generator bits =
  if bits <= 48 then
    QCheck.Gen.map
      (fun value -> U256.of_int value |> Result.get_ok)
      (QCheck.Gen.int_range 0 ((1 lsl bits) - 1))
  else u256_generator

let address_generator =
  QCheck.Gen.map
    (fun bytes -> Address.of_bytes bytes |> Result.get_ok)
    (QCheck.Gen.string_size (QCheck.Gen.return 20))

let string_generator = QCheck.Gen.string_size (QCheck.Gen.int_range 0 40)

let array_generator element =
  QCheck.Gen.list_size (QCheck.Gen.int_range 0 4) element

let packed_generator =
  let open QCheck.Gen in
  oneof
    [
      map (fun value -> Pack (Abi.bool, value)) bool;
      map (fun value -> Pack (Abi.Uint_small 8, value)) (small_generator 8);
      map (fun value -> Pack (Abi.Uint 32, value)) (uint_generator 32);
      map (fun value -> Pack (Abi.uint256, value)) u256_generator;
      map (fun value -> Pack (Abi.Int_small 16, value)) (int_range (-1000) 1000);
      map
        (fun value -> Pack (Abi.int256, value))
        (map i256_of_z (map Z.of_int (int_range (-100000) 100000)));
      map (fun value -> Pack (Abi.address, value)) address_generator;
      map (fun value -> Pack (Abi.string, value)) string_generator;
      map (fun value -> Pack (Abi.bytes, value)) string_generator;
      map
        (fun value -> Pack (Abi.Fixed_bytes 8, value))
        (string_size (return 8));
      map
        (fun values -> Pack (Abi.Array (Abi.Uint 16), values))
        (array_generator
           (map
              (fun value -> U256.of_int value |> Result.get_ok)
              (int_range 0 65_535)));
      map
        (fun values -> Pack (Abi.Array Abi.string, values))
        (array_generator string_generator);
      map
        (fun (first, second) ->
          Pack (Abi.tuple2 Abi.address Abi.uint256, (first, second)))
        (pair address_generator u256_generator);
      map
        (fun values -> Pack (Abi.Fixed_array (3, Abi.uint256), values))
        (list_size (return 3) u256_generator);
    ]

let packed_arbitrary =
  QCheck.make ~print:(fun (Pack (ty, _)) -> Abi.type_string ty) packed_generator

let roundtrip_property =
  QCheck.Test.make ~name:"ABI encode/decode roundtrip" ~count:300
    packed_arbitrary (fun (Pack (ty, value)) ->
      match Abi.encode ty value with
      | Error error ->
          Alcotest.failf "encode %s failed: %a" (Abi.type_string ty)
            Abi.pp_error error
      | Ok encoded -> (
          if String.length encoded mod 32 <> 0 then
            Alcotest.failf "encoding of %s is not word aligned"
              (Abi.type_string ty);
          match Abi.decode ty encoded with
          | Error error ->
              Alcotest.failf "decode %s failed: %a" (Abi.type_string ty)
                Abi.pp_error error
          | Ok decoded -> String.equal encoded (encode_ok ty decoded)))

let selector_property =
  QCheck.Test.make ~name:"distinct-arity selectors are stable" ~count:50
    (QCheck.make QCheck.Gen.nat) (fun salt ->
      let name = "f" ^ string_of_int salt in
      let signature = Abi.signature name Abi.[ Abi.address; Abi.uint256 ] in
      String.length signature > 0
      && String.length (Abi.selector name Abi.[ Abi.address; Abi.uint256 ]) = 4)

let qcheck name test = Qcheck_support.run name test

let tests =
  [
    Alcotest.test_case "type strings" `Quick test_type_strings;
    Alcotest.test_case "signatures and selectors" `Quick test_signatures;
    Alcotest.test_case "ethereum/tests vectors" `Quick test_abi_tests_vectors;
    Alcotest.test_case "roundtrip examples" `Quick test_roundtrip_examples;
    Alcotest.test_case "strict decoding" `Quick test_strict_decoding;
    Alcotest.test_case "encoding errors" `Quick test_encoding_errors;
    Alcotest.test_case "events" `Quick test_events;
    Alcotest.test_case "reverts" `Quick test_reverts;
    Alcotest.test_case "encode_call" `Quick test_encode_call;
    Alcotest.test_case "decode_tuple" `Quick test_decode_tuple;
    qcheck "roundtrip property" roundtrip_property;
    qcheck "selector property" selector_property;
  ]
