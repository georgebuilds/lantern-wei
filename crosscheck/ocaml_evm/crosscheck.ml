(* Cross-library checks between wei and reuna-labs/ocaml-evm.

   The two implementations share no code. This executable compares the parts
   that both expose as stable, pure APIs: hex and quantity codecs, the EIP-55
   address codec, U256 and hash values, Keccak-256, and the ABI value, type,
   selector, and encoding rules. The nightly workflow installs both libraries
   in a dedicated switch and runs this program.

   The transaction and RPC packages of ocaml-evm are not compared here: their
   opam metadata pins a private mirage-crypto fork for signing, which is not a
   suitable dependency for the release gate's cross-library evidence. *)

let failures = ref 0
let checks = ref 0

let check label condition =
  incr checks;
  if not condition then begin
    incr failures;
    Printf.eprintf "crosscheck failure: %s\n%!" label
  end

let check_string label expected actual =
  check
    (Printf.sprintf "%s: expected %S, got %S" label expected actual)
    (String.equal expected actual)

let check_z label expected actual =
  check
    (Printf.sprintf "%s: expected %s, got %s" label (Z.to_string expected)
       (Z.to_string actual))
    (Z.equal expected actual)

let byte_samples =
  [
    "";
    "\x00";
    "\x01";
    "\x7f";
    "\x80";
    String.make 55 'a';
    String.make 56 'a';
    "\x00\x01\x02\xfe\xff";
  ]

let test_hex () =
  List.iter
    (fun bytes ->
      let expected = Evm_types.Hex.encode bytes in
      check_string "hex.encode" expected (Wei.Hex.encode bytes);
      match (Wei.Hex.decode expected, Evm_types.Hex.decode expected) with
      | Ok ours, Ok theirs ->
          check_string "hex.decode" theirs ours;
          check_string "hex.decode payload" bytes ours
      | Error _, Error _ -> check "hex.decode rejects together" true
      | Ok _, Error _ | Error _, Ok _ ->
          check ("hex.decode agreement for " ^ expected) false)
    byte_samples;
  List.iter
    (fun text ->
      match (Wei.Hex.decode text, Evm_types.Hex.decode text) with
      | Ok ours, Ok theirs -> check_string "hex.decode odd" theirs ours
      | Error _, Error _ -> check "hex.decode rejects together" true
      | Ok _, Error _ | Error _, Ok _ ->
          check ("hex.decode disagreement for " ^ text) false)
    [ "0x"; "0x0"; "0x00"; "0xzz"; "00"; "0x0g"; "0xAbCd" ]

let quantities =
  [
    Z.zero;
    Z.one;
    Z.of_int 255;
    Z.of_int 256;
    Z.of_string "115792089237316195423570985008687907853269984665640564039457584007913129639935";
  ]

let test_quantities () =
  List.iter
    (fun value ->
      let ours = Wei.Hex.encode_quantity value in
      match Evm_types.Hex.encode_quantity value with
      | Ok theirs -> check_string "quantity.encode" theirs ours
      | Error _ -> check "quantity.encode error" false;
      match (Wei.Hex.decode_quantity ours, Evm_types.Hex.decode_quantity ours) with
      | Ok ours, Ok theirs -> check_z "quantity.decode" theirs ours
      | Error _, Error _ -> check "quantity.decode rejects together" true
      | Ok _, Error _ | Error _, Ok _ ->
          check "quantity.decode agreement" false)
    quantities

let test_u256 () =
  List.iter
    (fun value ->
      match
        ( Wei.U256.of_z value,
          Evm_types.Uint256.of_z value )
      with
      | Ok ours, Ok theirs ->
          check_string "u256" (Z.to_string (Evm_types.Uint256.to_z theirs))
            (Wei.U256.to_string ours)
      | Error _, Error _ -> check "u256 rejects together" true
      | Ok _, Error _ | Error _, Ok _ ->
          check ("u256 agreement for " ^ Z.to_string value) false)
    (quantities
    @ [ Z.minus_one; Z.shift_left Z.one 256; Z.sub (Z.shift_left Z.one 256) Z.one ])

let addresses =
  [
    "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23";
    "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed";
    "0xfB6916095ca1df60bB79Ce92cE3Ea74c37c5d359";
    "0xdbF03B407c01E7cD3CBea99509d93f8DDDC8C6FB";
    "0xD1220A0cf47c7B9Be7A2E6BA89F429762e7b9aDb";
    "0x0000000000000000000000000000000000000000";
  ]

let test_addresses () =
  List.iter
    (fun text ->
      match (Wei.Address.of_string text, Evm_types.Address.of_hex text) with
      | Ok ours, Ok theirs ->
          check_string "address checksum"
            (Evm_types.Address.to_checksum theirs)
            (Wei.Address.to_checksum ours);
          check_string "address bytes"
            (Evm_types.Address.to_bytes theirs)
            (Wei.Address.to_bytes ours)
      | Error _, Error _ -> check "address rejects together" true
      | Ok _, Error _ | Error _, Ok _ ->
          check ("address agreement for " ^ text) false)
    addresses;
  List.iter
    (fun text ->
      match (Wei.Address.of_string text, Evm_types.Address.of_hex text) with
      | Error _, Error _ -> check "invalid address rejects together" true
      | Ok _, Ok _ -> check ("invalid address accepted by both: " ^ text) false
      | Ok _, Error _ | Error _, Ok _ ->
          check ("invalid address disagreement for " ^ text) false)
    [ "0x"; "0x1234"; "0x5aaeb6053f3e94c9b9a09f33669435e7ef1bea" ]

let test_hashes () =
  List.iter
    (fun text ->
      match (Wei.Hash.of_hex text, Evm_types.Hash.of_hex text) with
      | Ok ours, Ok theirs ->
          check_string "hash hex" (Evm_types.Hash.to_hex theirs)
            (Wei.Hash.to_hex ours)
      | Error _, Error _ -> check "hash rejects together" true
      | Ok _, Error _ | Error _, Ok _ ->
          check ("hash agreement for " ^ text) false)
    [
      "0x" ^ String.make 64 '0';
      "0x1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a";
      "0x1234";
    ]

let keccak_samples =
  [
    "";
    "abc";
    "transfer(address,uint256)";
    String.make 136 'x';
    String.make 200 'y';
  ]

let test_keccak () =
  List.iter
    (fun input ->
      let ours = Wei.Keccak.hash input in
      let theirs = Evm_abi.keccak input in
      check_string "keccak raw" theirs (Wei.Hash.to_bytes ours))
    keccak_samples

let u256 text = Result.get_ok (Wei.U256.of_string text)

let check_abi label ours_ty theirs_ty ours_value theirs_value =
  check_string ("abi.type " ^ label) (Evm_abi.canonical_type theirs_ty)
    (Wei.Abi.type_string ours_ty);
  match
    (Wei.Abi.encode ours_ty ours_value, Evm_abi.encode theirs_value)
  with
  | Ok ours, Ok theirs ->
      check_string ("abi.encode " ^ label) theirs ours;
      (match
         (Wei.Abi.decode ours_ty ours, Evm_abi.decode [ theirs_ty ] ours)
       with
      | Ok _, Ok _ -> check ("abi.decode " ^ label) true
      | Error _, Error _ -> check ("abi.decode rejects together: " ^ label) true
      | Ok _, Error _ | Error _, Ok _ ->
          check ("abi.decode disagreement: " ^ label) false)
  | Error _, Error _ -> check ("abi.encode rejects together: " ^ label) true
  | Ok _, Error _ | Error _, Ok _ ->
      check ("abi.encode disagreement: " ^ label) false

let test_abi () =
  check_abi "uint256" Wei.Abi.uint256 (Evm_abi.TUint 256) (u256 "42")
    [ Evm_abi.Uint (Z.of_int 42) ];
  check_abi "address" Wei.Abi.address Evm_abi.TAddress
    (Result.get_ok
       (Wei.Address.of_string "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23"))
    [
      Evm_abi.Address
        (Result.get_ok
           (Evm_types.Hex.decode
              "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23"));
    ];
  check_abi "bool" Wei.Abi.bool Evm_abi.TBool true [ Evm_abi.Bool true ];
  check_abi "string" Wei.Abi.string Evm_abi.TString "hello"
    [ Evm_abi.String "hello" ];
  check_abi "bytes" Wei.Abi.bytes Evm_abi.TBytes "\x00\x01\xff"
    [ Evm_abi.Bytes "\x00\x01\xff" ];
  check_abi "uint8[]" (Wei.Abi.Array (Wei.Abi.Uint 8))
    (Evm_abi.TArray (Evm_abi.TUint 8))
    [ u256 "1"; u256 "2"; u256 "3" ]
    [
      Evm_abi.Array
        [
          Evm_abi.Uint Z.one;
          Evm_abi.Uint (Z.of_int 2);
          Evm_abi.Uint (Z.of_int 3);
        ];
    ];
  check_abi "uint256[2]"
    (Wei.Abi.Fixed_array (2, Wei.Abi.uint256))
    (Evm_abi.TFixedArray (Evm_abi.TUint 256, 2))
    [ u256 "7"; u256 "8" ]
    [
      Evm_abi.FixedArray
        [ Evm_abi.Uint (Z.of_int 7); Evm_abi.Uint (Z.of_int 8) ];
    ];
  check_abi "(string,uint256)"
    (Wei.Abi.tuple2 Wei.Abi.string Wei.Abi.uint256)
    (Evm_abi.TTuple [ Evm_abi.TString; Evm_abi.TUint 256 ])
    ("hi", u256 "9")
    [
      Evm_abi.Tuple
        [ Evm_abi.String "hi"; Evm_abi.Uint (Z.of_int 9) ];
    ];
  let check_selector name signature params =
    let expected = Evm_abi.selector signature in
    check_string ("abi.selector " ^ signature) expected
      (Wei.Abi.selector name params)
  in
  check_selector "transfer" "transfer(address,uint256)"
    Wei.Abi.[ Wei.Abi.Address; Wei.Abi.Uint 256 ];
  check_selector "balanceOf" "balanceOf(address)" Wei.Abi.[ Wei.Abi.Address ];
  check_selector "f" "f(uint8[])" Wei.Abi.[ Wei.Abi.Array (Wei.Abi.Uint 8) ]

let test_decode_agreement () =
  let encoded =
    Result.get_ok
      (Wei.Abi.encode
         (Wei.Abi.tuple2 Wei.Abi.string Wei.Abi.uint256)
         ("hello", u256 "123456789"))
  in
  match
    ( Wei.Abi.decode (Wei.Abi.tuple2 Wei.Abi.string Wei.Abi.uint256) encoded,
      Evm_abi.decode [ Evm_abi.TTuple [ Evm_abi.TString; Evm_abi.TUint 256 ] ] encoded )
  with
  | Ok (text, value), Ok [ Evm_abi.Tuple [ Evm_abi.String theirs; Evm_abi.Uint number ] ] ->
      check_string "abi.decode string" theirs text;
      check_z "abi.decode number" number (Wei.U256.to_z value)
  | _ -> check "abi.decode agreement" false

let () =
  test_hex ();
  test_quantities ();
  test_u256 ();
  test_addresses ();
  test_hashes ();
  test_keccak ();
  test_abi ();
  test_decode_agreement ();
  Printf.printf "ocaml-evm crosscheck: %d checks, %d failure(s)\n%!" !checks
    !failures;
  if !failures <> 0 then exit 1
