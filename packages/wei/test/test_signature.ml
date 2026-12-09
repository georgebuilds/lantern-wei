let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error _ -> Alcotest.failf "invalid hash %s" text

let secret text =
  match Signature.secret_key_of_hex text with
  | Ok key -> key
  | Error error ->
      Alcotest.failf "invalid secret key: %a" Signature.pp_error error

let parity_name = function Signature.Even -> "Even" | Signature.Odd -> "Odd"

let check_signature (r, s, parity) signature =
  Alcotest.(check string)
    "r"
    (U256.to_string (u256 r))
    (U256.to_string (Signature.r signature));
  Alcotest.(check string)
    "s"
    (U256.to_string (u256 s))
    (U256.to_string (Signature.s signature));
  Alcotest.(check string)
    "parity" (parity_name parity)
    (parity_name (Signature.parity signature))

let equal_signature left right =
  U256.equal (Signature.r left) (Signature.r right)
  && U256.equal (Signature.s left) (Signature.s right)
  && Signature.parity left = Signature.parity right

let order =
  Z.of_string
    "0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141"

let private_key =
  "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"

let digest =
  hash "0xac5910f06e511e11588ec37f377802954f2dab4df0a7a3cce1b1bc8903433bd0"

let test_signing_vector () =
  let signature = Signature.sign (secret private_key) digest in
  check_signature
    ( "0xd829c4c12be16f98f83f2830d5801da0a30ee14df5a1207624812452172b8bd2",
      "0x1d12da14e98c2d9d5fa111e845ab47a3102f2839f653ce854ec46bee498de19f",
      Signature.Even )
    signature;
  Alcotest.(check string)
    "address" "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23"
    (Signature.recover_address digest signature
    |> Result.get_ok |> Address.to_hex);
  let public_key = Signature.recover digest signature |> Result.get_ok in
  Alcotest.(check bool)
    "verify" true
    (Signature.verify public_key digest signature);
  Alcotest.(check bool)
    "wrong digest" false
    (Signature.verify public_key
       (hash
          "0xac5910f06e511e11588ec37f377802954f2dab4df0a7a3cce1b1bc8903433bd1")
       signature);
  Alcotest.(check bool)
    "public key matches secret" true
    (String.equal
       (Signature.public_key_to_bytes public_key)
       (Signature.public_key_to_bytes
          (Signature.public_key (secret private_key))));
  Alcotest.(check bool)
    "deterministic" true
    (equal_signature signature (Signature.sign (secret private_key) digest))

let strip0x text =
  if String.length text >= 2 && String.sub text 0 2 = "0x" then
    String.sub text 2 (String.length text - 2)
  else text

let eip2098_vectors =
  [
    ( "0xa1de988600a42c4b4ab089b619297c17d53cffae5d5120d82d8a92d0bb3b78f2",
      "0x68a020a209d3d56c46f38cc50a33f704f4a9a10a59377f8dd762ac66910e9b90",
      "0x7e865ad05c4035ab5792787d4a0297a43617ae897930a6fe4d822b8faea52064",
      Signature.Even );
    ( "0xac33ec93c768b669bdb542a85baebaf7342d35fc9ad8fc0bbc1b852c6f8bf021",
      "0x9328da16089fcba9bececa81663203989f2df5fe1faa6291a45381c81bd17f76",
      "0x939c6d6b623b42da56557e5e734a43dc83345ddfadec52cbe24d0cc64f550793",
      Signature.Odd );
  ]

let test_eip2098 () =
  let key =
    secret "0x1234567890123456789012345678901234567890123456789012345678901234"
  in
  List.iter
    (fun (digest, r, compact_s, parity) ->
      let digest = hash digest in
      let expected = "0x" ^ strip0x r ^ strip0x compact_s in
      let signature = Signature.sign key digest in
      Alcotest.(check string)
        "to_compact"
        (String.lowercase_ascii expected)
        (Hex.encode (Signature.to_compact signature));
      Alcotest.(check string)
        "parity" (parity_name parity)
        (parity_name (Signature.parity signature));
      match Hex.decode expected with
      | Error _ -> Alcotest.fail "invalid expected compact signature"
      | Ok bytes -> (
          match Signature.of_compact bytes with
          | Ok parsed ->
              Alcotest.(check string)
                "compact roundtrip"
                (String.lowercase_ascii expected)
                (Hex.encode (Signature.to_compact parsed));
              Alcotest.(check bool)
                "r" true
                (U256.equal (u256 r) (Signature.r parsed))
          | Error error ->
              Alcotest.failf "compact parse failed: %a" Signature.pp_error error
          ))
    eip2098_vectors

let test_low_s () =
  let signature = Signature.sign (secret private_key) digest in
  Alcotest.(check bool)
    "sign produces low s" true
    (Signature.is_low_s signature);
  let high_s =
    U256.of_z (Z.sub order (U256.to_z (Signature.s signature))) |> Result.get_ok
  in
  let high =
    Signature.of_r_s ~r:(Signature.r signature) ~s:high_s ~parity:Signature.Odd
    |> Result.get_ok
  in
  Alcotest.(check bool) "high s is high" false (Signature.is_low_s high);
  Alcotest.(check bool)
    "high s fails verify" false
    (Signature.verify
       (Signature.recover digest signature |> Result.get_ok)
       digest high);
  let normalized = Signature.normalize_low_s high in
  Alcotest.(check bool)
    "normalized s" true
    (U256.equal (Signature.s signature) (Signature.s normalized));
  Alcotest.(check string)
    "normalized parity" "Even"
    (parity_name (Signature.parity normalized));
  Alcotest.(check string)
    "recovery still works" "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23"
    (Signature.recover_address digest high |> Result.get_ok |> Address.to_hex)

let test_der () =
  let components =
    Signature.components (Signature.sign (secret private_key) digest)
  in
  let der = Signature.to_der components in
  (match Signature.of_der der with
  | Ok parsed ->
      let { Signature.r; s } = components in
      let { Signature.r = parsed_r; s = parsed_s } = parsed in
      Alcotest.(check bool) "r" true (U256.equal r parsed_r);
      Alcotest.(check bool) "s" true (U256.equal s parsed_s)
  | Error error ->
      Alcotest.failf "DER parse failed: %a" Signature.pp_error error);
  (match Hex.decode "0x3006020101020102" with
  | Ok minimal -> (
      match Signature.of_der minimal with
      | Ok parsed ->
          let { Signature.r; s } = parsed in
          Alcotest.(check string) "minimal r" "1" (U256.to_string r);
          Alcotest.(check string) "minimal s" "2" (U256.to_string s)
      | Error _ -> Alcotest.fail "minimal DER rejected")
  | Error _ -> Alcotest.fail "invalid minimal DER fixture");
  let invalid =
    [ "0x3006020180020102"; "0x300702020001020102"; "0x300602010102010200" ]
  in
  List.iter
    (fun text ->
      match Hex.decode text with
      | Error _ -> Alcotest.failf "bad test hex %s" text
      | Ok bytes -> (
          match Signature.of_der bytes with
          | Error Signature.Invalid_der -> ()
          | _ -> Alcotest.failf "accepted invalid DER %s" text))
    invalid

let test_invalid_keys () =
  (match Signature.secret_key_of_hex ("0x" ^ String.make 64 '0') with
  | Error Signature.Invalid_secret_key -> ()
  | _ -> Alcotest.fail "zero secret key accepted");
  (match Signature.secret_key_of_hex ("0x" ^ String.make 64 'f') with
  | Error Signature.Invalid_secret_key -> ()
  | _ -> Alcotest.fail "out-of-range secret key accepted");
  (match Signature.public_key_of_bytes (String.make 64 '\000') with
  | Error Signature.Invalid_public_key -> ()
  | _ -> Alcotest.fail "zero public key accepted");
  match Signature.of_r_s ~r:U256.zero ~s:U256.one ~parity:Signature.Even with
  | Error Signature.Invalid_r -> ()
  | _ -> Alcotest.fail "zero r accepted"

let test_bounds () =
  let n = U256.of_z order |> Result.get_ok in
  let half = U256.of_z (Z.shift_right order 1) |> Result.get_ok in
  let above_half =
    U256.of_z (Z.succ (Z.shift_right order 1)) |> Result.get_ok
  in
  (match Signature.of_r_s ~r:n ~s:U256.one ~parity:Signature.Even with
  | Error Signature.Invalid_r -> ()
  | _ -> Alcotest.fail "r = n accepted");
  (match Signature.of_r_s ~r:U256.one ~s:n ~parity:Signature.Even with
  | Error Signature.Invalid_s -> ()
  | _ -> Alcotest.fail "s = n accepted");
  (match Signature.of_r_s ~r:U256.one ~s:U256.zero ~parity:Signature.Even with
  | Error Signature.Invalid_s -> ()
  | _ -> Alcotest.fail "s = 0 accepted");
  let at_half =
    Signature.of_r_s ~r:U256.one ~s:half ~parity:Signature.Even |> Result.get_ok
  in
  let over_half =
    Signature.of_r_s ~r:U256.one ~s:above_half ~parity:Signature.Even
    |> Result.get_ok
  in
  Alcotest.(check bool) "s = n/2 is low" true (Signature.is_low_s at_half);
  Alcotest.(check bool)
    "s = n/2 + 1 is high" false
    (Signature.is_low_s over_half);
  let near = U256.of_z (Z.of_int 2) |> Result.get_ok in
  let compact_high_s = U256.to_be_bytes near ^ U256.to_be_bytes above_half in
  match Signature.of_compact compact_high_s with
  | Error Signature.Invalid_compact -> ()
  | _ -> Alcotest.fail "high-s compact signature accepted"

let test_compressed_public_key () =
  let secret_key = secret private_key in
  let raw = Signature.public_key_to_bytes (Signature.public_key secret_key) in
  let x = String.sub raw 0 32 in
  let y = String.sub raw 32 32 in
  let prefix = if Char.code y.[31] land 1 = 0 then '\002' else '\003' in
  let compressed = String.make 1 prefix ^ x in
  match Signature.public_key_of_bytes compressed with
  | Error error ->
      Alcotest.failf "compressed key rejected: %a" Signature.pp_error error
  | Ok key ->
      Alcotest.(check string)
        "64-byte form" raw
        (Signature.public_key_to_bytes key);
      Alcotest.(check string)
        "address"
        (Signature.address secret_key |> Address.to_hex)
        (Signature.address_of_public_key key |> Address.to_hex)

let recovery_property =
  QCheck.Test.make ~name:"sign and recover" ~count:50
    (QCheck.make (QCheck.Gen.string_size (QCheck.Gen.return 32)))
    (fun digest_bytes ->
      let keys =
        [
          "0x0000000000000000000000000000000000000000000000000000000000000001";
          "0x0000000000000000000000000000000000000000000000000000000000000002";
          "0x1234567890123456789012345678901234567890123456789012345678901234";
          "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318";
        ]
      in
      List.for_all
        (fun key ->
          let secret_key = secret key in
          let digest = Hash.of_bytes digest_bytes |> Result.get_ok in
          let signature = Signature.sign secret_key digest in
          Signature.is_low_s signature
          && Signature.verify (Signature.public_key secret_key) digest signature
          && Address.equal
               (Signature.address secret_key)
               (Signature.recover_address digest signature |> Result.get_ok))
        keys)

let test_randomize () =
  let before = Signature.sign (secret private_key) digest in
  let seed = String.init 32 (fun index -> Char.chr (index * 7 land 0xff)) in
  (match Signature.randomize ~seed with
  | Ok () -> ()
  | Error error ->
      Alcotest.failf "randomization failed: %a" Signature.pp_error error);
  let after = Signature.sign (secret private_key) digest in
  Alcotest.(check bool)
    "randomization does not change signatures" true
    (equal_signature before after);
  Alcotest.(check string)
    "address" "0x2c7536e3605d9c16a7a3d7b1898e529396a65c23"
    (Signature.recover_address digest after |> Result.get_ok |> Address.to_hex);
  match Signature.randomize ~seed:"short" with
  | Error Signature.Invalid_seed -> ()
  | _ -> Alcotest.fail "short randomization seed accepted"

let test_65_byte () =
  let signature = Signature.sign (secret private_key) digest in
  let bytes = Signature.to_bytes signature in
  Alcotest.(check int) "length" 65 (String.length bytes);
  let v = Char.code bytes.[64] in
  Alcotest.(check bool) "v is 27 or 28" true (v = 27 || v = 28);
  (match Signature.of_bytes bytes with
  | Ok parsed ->
      Alcotest.(check bool) "roundtrip" true (equal_signature signature parsed)
  | Error error ->
      Alcotest.failf "65-byte parse failed: %a" Signature.pp_error error);
  let with_v value = String.sub bytes 0 64 ^ String.make 1 (Char.chr value) in
  List.iter
    (fun value ->
      match Signature.of_bytes (with_v value) with
      | Ok parsed ->
          let expected =
            if value = 0 || value = 27 then Signature.Even else Signature.Odd
          in
          Alcotest.(check string)
            "parity" (parity_name expected)
            (parity_name (Signature.parity parsed))
      | Error error ->
          Alcotest.failf "v = %d was rejected: %a" value Signature.pp_error
            error)
    [ 0; 1; 27; 28 ];
  List.iter
    (fun value ->
      match Signature.of_bytes (with_v value) with
      | Error (Signature.Invalid_v _) -> ()
      | _ -> Alcotest.failf "v = %d was accepted" value)
    [ 2; 26; 29; 35; 255 ];
  (match Signature.of_bytes (String.sub bytes 0 64) with
  | Error (Signature.Invalid_length 64) -> ()
  | _ -> Alcotest.fail "64-byte signature was accepted");
  let high_s =
    U256.of_z (Z.sub order (U256.to_z (Signature.s signature))) |> Result.get_ok
  in
  let high =
    Signature.of_r_s ~r:(Signature.r signature) ~s:high_s ~parity:Signature.Even
    |> Result.get_ok
  in
  let high_bytes = Signature.to_bytes high in
  match Signature.of_bytes high_bytes with
  | Ok parsed ->
      Alcotest.(check bool)
        "to_bytes normalizes high s" true
        (Signature.is_low_s parsed);
      Alcotest.(check bool)
        "normalized signature matches" true
        (equal_signature (Signature.normalize_low_s high) parsed)
  | Error error ->
      Alcotest.failf "normalized 65-byte parse failed: %a" Signature.pp_error
        error

let qcheck name test = Qcheck_support.run name test

let tests =
  [
    Alcotest.test_case "signing vector" `Quick test_signing_vector;
    Alcotest.test_case "EIP-2098 vectors" `Quick test_eip2098;
    Alcotest.test_case "low-s" `Quick test_low_s;
    Alcotest.test_case "DER" `Quick test_der;
    Alcotest.test_case "invalid keys" `Quick test_invalid_keys;
    Alcotest.test_case "scalar bounds" `Quick test_bounds;
    Alcotest.test_case "compressed public key" `Quick test_compressed_public_key;
    Alcotest.test_case "context randomization" `Quick test_randomize;
    Alcotest.test_case "65-byte format" `Quick test_65_byte;
    qcheck "recovery property" recovery_property;
  ]
