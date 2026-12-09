let key =
  match
    Signature.secret_key_of_hex
      "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"
  with
  | Ok key -> key
  | Error error -> Alcotest.failf "invalid key: %a" Signature.pp_error error

let signer = Signature.address key

let signature_of_hex text =
  match Hex.decode text with
  | Error error -> Alcotest.failf "invalid hex: %a" Hex.pp_error error
  | Ok bytes -> (
      match Signature.of_bytes bytes with
      | Ok signature -> signature
      | Error error ->
          Alcotest.failf "invalid signature: %a" Signature.pp_error error)

let vectors =
  [
    ( "",
      "0x5f35dce98ba4fba25530a026ed80b2cecdaa31091ba4958b99b52ea1d068adad",
      "0x8a68b4e66cd2b575338e16069d7b65f6f67c7ceae8945dccf8cb7bdb06278d933dd9c888f3444ca4698464079a067ad3cfffe96d493b8ecf56885169d0fdfe7d1b"
    );
    ( "Hello, world!",
      "0xb453bd4e271eed985cbab8231da609c4ce0a9cf1f763b6c1594e76315510e0f1",
      "0x2a73ec42acd33331635dcab78139d763b36ba303fc64940acd5f6797f83a78e16cf49ce6937869cf5144c10c3bcfc07d25a3155cd96315176775c812f700173a1c"
    );
    ( "Hello World",
      "0xa1de988600a42c4b4ab089b619297c17d53cffae5d5120d82d8a92d0bb3b78f2",
      "0x6f267aa61dda3067280942299172e2b9f6b4252b492e7c0343ecce6e7edfe0b24110a805ba6777e4303501ea9dfae133855f4ee2e34fd0444bb23d11f296eef31c"
    );
    ( "こんにちは",
      "0xdc0823221878132a64a0cbbe349ba3474bb7bef0c388a83c036a83805f28e3a5",
      "0x79fa6f66e1d45f65c1f69836afbe686ce48c155ab64ab114ffa8702d057217602174a71c5a246896bc9c08e9d7a5a5e3304fe33447688a5c195506cd1fb7c8d71b"
    );
  ]

let test_hashes () =
  List.iter
    (fun (message, expected, _) ->
      Alcotest.(check string)
        (Printf.sprintf "hash %S" message)
        (String.lowercase_ascii expected)
        (Hash.to_hex (Message.hash message)))
    vectors

let test_sign_and_recover () =
  List.iter
    (fun (message, _, expected_signature) ->
      let expected = signature_of_hex expected_signature in
      let actual = Message.sign key message in
      Alcotest.(check string)
        (Printf.sprintf "r for %S" message)
        (U256.to_hex (Signature.r expected))
        (U256.to_hex (Signature.r actual));
      Alcotest.(check string)
        (Printf.sprintf "s for %S" message)
        (U256.to_hex (Signature.s expected))
        (U256.to_hex (Signature.s actual));
      (match Message.recover message actual with
      | Ok address ->
          Alcotest.(check bool) "signer" true (Address.equal address signer)
      | Error error ->
          Alcotest.failf "recover failed: %a" Message.pp_error error);
      match Message.recover (message ^ "!") actual with
      | Ok address ->
          Alcotest.(check bool)
            "tampered message recovers a different address" false
            (Address.equal address signer)
      | Error _ -> ())
    vectors

let test_prefix () =
  Alcotest.(check string)
    "empty prefix" "\x19Ethereum Signed Message:\n0"
    (Message.prefixed_message "");
  Alcotest.(check string)
    "byte length" "\x19Ethereum Signed Message:\n13Hello, world!"
    (Message.prefixed_message "Hello, world!");
  Alcotest.(check string)
    "UTF-8 length is bytes" "\x19Ethereum Signed Message:\n15こんにちは"
    (Message.prefixed_message "こんにちは")

let tests =
  [
    Alcotest.test_case "hash vectors" `Quick test_hashes;
    Alcotest.test_case "sign and recover" `Quick test_sign_and_recover;
    Alcotest.test_case "prefix" `Quick test_prefix;
  ]
