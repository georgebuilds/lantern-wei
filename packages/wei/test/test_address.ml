let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error ->
      Alcotest.failf "invalid address %s: %a" text Address.pp_error error

let hash text = Hash.of_hex text |> Result.get_ok
let bytes text = Hex.decode text |> Result.get_ok

let eip55_vectors =
  [
    ( "0x52908400098527886e0f7030069857d2e4169ee7",
      "0x52908400098527886E0F7030069857D2E4169EE7" );
    ( "0x8617e340b3d01fa5f11f306f4090fd50e238070d",
      "0x8617E340B3D01FA5F11F306F4090FD50E238070D" );
    ( "0xde709f2102306220921060314715629080e2fb77",
      "0xde709f2102306220921060314715629080e2fb77" );
    ( "0x27b1fdb04752bbc536007a920d24acb045561c26",
      "0x27b1fdb04752bbc536007a920d24acb045561c26" );
    ( "0x5aaeb6053f3e94c9b9a09f33669435e7ef1beaed",
      "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed" );
    ( "0xfb6916095ca1df60bb79ce92ce3ea74c37c5d359",
      "0xfB6916095ca1df60bB79Ce92cE3Ea74c37c5d359" );
    ( "0xdbf03b407c01e7cd3cbea99509d93f8dddc8c6fb",
      "0xdbF03B407c01E7cD3CBea99509d93f8DDDC8C6FB" );
    ( "0xd1220a0cf47c7b9be7a2e6ba89f429762e7b9adb",
      "0xD1220A0cf47c7B9Be7A2E6BA89F429762e7b9aDb" );
  ]

let test_eip55 () =
  List.iter
    (fun (lower, checksum) ->
      Alcotest.(check string)
        lower checksum
        (Address.to_checksum (address lower));
      Alcotest.(check string)
        ("parse " ^ checksum)
        (Address.to_hex (address lower))
        (Address.to_hex (address checksum));
      Alcotest.(check string)
        ("uppercase " ^ lower)
        (Address.to_hex (address lower))
        (Address.to_hex (address (String.uppercase_ascii lower))))
    eip55_vectors

let test_bad_checksum () =
  let bad = "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD" in
  match Address.of_string bad with
  | Error Address.Bad_checksum -> ()
  | Error error ->
      Alcotest.failf "expected Bad_checksum, got %a" Address.pp_error error
  | Ok _ -> Alcotest.fail "expected a checksum failure"

let test_errors () =
  (match Address.of_string "0x123" with
  | Error (Address.Wrong_length 3) -> ()
  | _ -> Alcotest.fail "expected Wrong_length 3");
  (match Address.of_string "0x00zz000000000000000000000000000000000000" with
  | Error (Address.Hex (Hex.Invalid_char 4)) -> ()
  | _ -> Alcotest.fail "expected Invalid_char 4");
  (match Address.of_bytes "abc" with
  | Error (Address.Wrong_length 3) -> ()
  | _ -> Alcotest.fail "expected Wrong_length 3");
  Alcotest.(check string)
    "zero" "0x0000000000000000000000000000000000000000"
    (Address.to_hex Address.zero)

let create_vectors =
  [
    ( "0x0000000000000000000000000000000000000000",
      0,
      "0xBd770416a3345F91E4B34576cb804a576fa48EB1" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      0,
      "0xcd234A471b72ba2F1Ccf0A70FCABA648a5eeCD8d" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      1,
      "0x343c43A37D37dfF08AE8C4A11544c718AbB4fCF8" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      2,
      "0xf778B86FA74E846c4f0a1fBd1335FE81c00a0C91" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      3,
      "0xffFd933A0bC612844eaF0C6Fe3E5b8E9B6C1d19c" );
    ( "0xdeadbeef00000000000000000000000000000000",
      42,
      "0xDA63313c2c104E17384475EF5d49E5F0787B2908" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      127,
      "0x06d9a77f5E4b311Bae8D559DB9CDB4dF94104aA0" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      128,
      "0x08e190dcB7b73F5fcDAbb43e102215c83659A76D" );
    ( "0x6ac7ea33f8831ea9dcc53393aaa88b25a785dbf0",
      256,
      "0x3837C1Ae70354f670550C746580199Ac6a73Cb0a" );
  ]

let test_create () =
  List.iter
    (fun (sender, nonce, expected) ->
      Alcotest.(check string)
        (string_of_int nonce)
        (String.lowercase_ascii expected)
        (Address.to_hex
           (Address.create ~sender:(address sender) ~nonce:(Z.of_int nonce))))
    create_vectors;
  match Address.create ~sender:Address.zero ~nonce:(Z.of_int (-1)) with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "expected Invalid_argument for a negative nonce"

let create2_vectors =
  [
    ( "0x0000000000000000000000000000000000000000",
      "0x0000000000000000000000000000000000000000000000000000000000000000",
      "0x00",
      "0x4D1A2e2bB4F88F0250f26Ffff098B0b30B26BF38" );
    ( "0xdeadbeef00000000000000000000000000000000",
      "0x0000000000000000000000000000000000000000000000000000000000000000",
      "0x00",
      "0xB928f69Bb1D91Cd65274e3c79d8986362984fDA3" );
    ( "0xdeadbeef00000000000000000000000000000000",
      "0x000000000000000000000000feed000000000000000000000000000000000000",
      "0x00",
      "0xD04116cDd17beBE565EB2422F2497E06cC1C9833" );
    ( "0x0000000000000000000000000000000000000000",
      "0x0000000000000000000000000000000000000000000000000000000000000000",
      "0xdeadbeef",
      "0x70f2b2914A2a4b783FaEFb75f459A580616Fcb5e" );
    ( "0x00000000000000000000000000000000deadbeef",
      "0x00000000000000000000000000000000000000000000000000000000cafebabe",
      "0xdeadbeef",
      "0x60f3f640a8508fC6a86d45DF051962668E1e8AC7" );
    ( "0x0000000000000000000000000000000000000000",
      "0x0000000000000000000000000000000000000000000000000000000000000000",
      "0x",
      "0xE33C0C7F7df4809055C3ebA6c09CFe4BaF1BD9e0" );
    ( "0x00000000000000000000000000000000deadbeef",
      "0x00000000000000000000000000000000000000000000000000000000cafebabe",
      "0xdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeef",
      "0x1d8bfDC5D46DC4f61D6b6115972536eBE6A8854C" );
  ]

let test_create2 () =
  List.iter
    (fun (deployer, salt, init_code, expected) ->
      let init_code_hash = Keccak.hash (bytes init_code) in
      Alcotest.(check string)
        expected
        (String.lowercase_ascii expected)
        (Address.to_hex
           (Address.create2 ~deployer:(address deployer) ~salt:(hash salt)
              ~init_code_hash)))
    create2_vectors

let checksum_roundtrip =
  QCheck.Test.make ~name:"checksum roundtrip" ~count:100
    (QCheck.make (QCheck.Gen.string_size (QCheck.Gen.return 20)))
    (fun raw ->
      match Address.of_bytes raw with
      | Error _ -> false
      | Ok address ->
          let checksum = Address.to_checksum address in
          Address.of_string checksum
          |> Result.fold ~ok:(Address.equal address) ~error:(fun _ -> false))

let qcheck name test =
  Alcotest.test_case name `Quick (fun () ->
      QCheck.Test.check_exn ~rand:(Random.State.make_self_init ()) test)

let tests =
  [
    Alcotest.test_case "EIP-55" `Quick test_eip55;
    Alcotest.test_case "bad checksum" `Quick test_bad_checksum;
    Alcotest.test_case "errors" `Quick test_errors;
    Alcotest.test_case "CREATE" `Quick test_create;
    Alcotest.test_case "CREATE2" `Quick test_create2;
    qcheck "checksum property" checksum_roundtrip;
  ]
