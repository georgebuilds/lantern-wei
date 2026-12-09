let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let address text =
  match Address.of_string text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let secret text =
  match Signature.secret_key_of_hex text with
  | Ok key -> key
  | Error error ->
      Alcotest.failf "invalid secret key: %a" Signature.pp_error error

let private_key =
  "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"

let other_private_key =
  "0x1234567890123456789012345678901234567890123456789012345678901234"

let order =
  Z.of_string
    "0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141"

let der_of_signature signature =
  Signature.to_der (Signature.components signature)

let high_s_der signature =
  let high_s =
    U256.of_z (Z.sub order (U256.to_z (Signature.s signature))) |> Result.get_ok
  in
  Signature.to_der { Signature.r = Signature.r signature; s = high_s }

let transaction () =
  Transaction.Eip1559
    {
      chain_id = U256.one;
      nonce = U256.zero;
      max_priority_fee_per_gas = u256 "2";
      max_fee_per_gas = u256 "30";
      gas = u256 "21000";
      to_ = Some (address "0x000000000000000000000000000000000000dead");
      value = u256 "1000000000000000000";
      data = "";
      access_list = [];
    }

let test_der_round_trip () =
  let key = secret private_key in
  let expected = Signature.address key in
  let digest = Keccak.hash "kms der round trip" in
  let signature = Signature.sign key digest in
  match
    Kms.signature_of_der ~digest ~der:(der_of_signature signature) ~expected
  with
  | Error error -> Alcotest.failf "DER adaptation failed: %a" Kms.pp_error error
  | Ok adapted ->
      Alcotest.(check bool) "low s" true (Signature.is_low_s adapted);
      Alcotest.(check bool)
        "same signature" true
        (Signature.equal signature adapted);
      (match Signature.recover_address digest adapted with
      | Ok recovered ->
          Alcotest.(check string)
            "recovered address" (Address.to_hex expected)
            (Address.to_hex recovered)
      | Error error ->
          Alcotest.failf "recovery failed: %a" Signature.pp_error error);
      Alcotest.(check bool)
        "error printer" true
        (String.length (Format.asprintf "%a" Kms.pp_error Recovery_failed) > 0)

let test_high_s () =
  let key = secret private_key in
  let expected = Signature.address key in
  let digest = Keccak.hash "kms high s" in
  let signature = Signature.sign key digest in
  match Kms.signature_of_der ~digest ~der:(high_s_der signature) ~expected with
  | Error error ->
      Alcotest.failf "high-s adaptation failed: %a" Kms.pp_error error
  | Ok adapted ->
      Alcotest.(check bool) "normalized low s" true (Signature.is_low_s adapted);
      Alcotest.(check bool)
        "same as the original low-s signature" true
        (Signature.equal signature adapted)

let test_invalid_input () =
  let key = secret private_key in
  let expected = Signature.address key in
  let digest = Keccak.hash "kms invalid" in
  (match Kms.signature_of_der ~digest ~der:"not DER" ~expected with
  | Error (Kms.Invalid_der _) -> ()
  | _ -> Alcotest.fail "invalid DER was accepted");
  let signature = Signature.sign key digest |> der_of_signature in
  let wrong = address "0x0000000000000000000000000000000000000001" in
  match Kms.signature_of_der ~digest ~der:signature ~expected:wrong with
  | Error (Kms.Wrong_address _) | Error Kms.Recovery_failed -> ()
  | Error error ->
      Alcotest.failf "wrong address returned the wrong error: %a" Kms.pp_error
        error
  | Ok _ -> Alcotest.fail "a signature for another address was accepted"

let simulated_kms key =
 fun ~digest -> Ok (der_of_signature (Signature.sign key digest))

let test_simulated_kms () =
  let key = secret other_private_key in
  let expected = Signature.address key in
  let seen_digest = ref None in
  let sign_der ~digest =
    seen_digest := Some digest;
    (simulated_kms key) ~digest
  in
  let signer = Kms.signer ~address:expected ~sign_der in
  Alcotest.(check string)
    "signer address" (Address.to_hex expected)
    (Address.to_hex signer.Signer.address);
  let unsigned = transaction () in
  let payload = Signer.Transaction unsigned in
  let signature =
    match signer.Signer.sign payload with
    | Ok signature -> signature
    | Error error ->
        Alcotest.failf "simulated KMS signing failed: %a" Error.pp error
  in
  (match !seen_digest with
  | Some digest ->
      Alcotest.(check string)
        "adapter used Signer.digest"
        (Hash.to_hex (Signer.digest payload))
        (Hash.to_hex digest)
  | None -> Alcotest.fail "the adapter did not call sign_der");
  (match Transaction.sign_with unsigned signature with
  | Error error ->
      Alcotest.failf "transaction attachment failed: %a" Transaction.pp_error
        error
  | Ok signed -> (
      match Transaction.sender signed with
      | Ok sender ->
          Alcotest.(check string)
            "transaction sender" (Address.to_hex expected)
            (Address.to_hex sender)
      | Error error ->
          Alcotest.failf "transaction sender failed: %a" Transaction.pp_error
            error));
  let message = "kms message" in
  let message_signature =
    signer.Signer.sign (Signer.Message message) |> Result.get_ok
  in
  (match Message.recover message message_signature with
  | Ok recovered ->
      Alcotest.(check string)
        "message signer" (Address.to_hex expected) (Address.to_hex recovered)
  | Error error ->
      Alcotest.failf "message recovery failed: %a" Message.pp_error error);
  let wrong_address = address "0x0000000000000000000000000000000000000002" in
  let wrong_signer = Kms.signer ~address:wrong_address ~sign_der in
  (match wrong_signer.Signer.sign (Signer.Message message) with
  | Error (Error.Signer _) -> ()
  | _ -> Alcotest.fail "a signature for another address was accepted");
  let failing =
    Kms.signer ~address:expected ~sign_der:(fun ~digest:_ ->
        Error (Error.Signer "kms unavailable"))
  in
  match failing.Signer.sign (Signer.Message message) with
  | Error (Error.Signer "kms unavailable") -> ()
  | _ -> Alcotest.fail "a transport error was not returned unchanged"

let tests =
  [
    Alcotest.test_case "DER round trip" `Quick test_der_round_trip;
    Alcotest.test_case "high s" `Quick test_high_s;
    Alcotest.test_case "invalid input" `Quick test_invalid_input;
    Alcotest.test_case "simulated KMS" `Quick test_simulated_kms;
  ]
