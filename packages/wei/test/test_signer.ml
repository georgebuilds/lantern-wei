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

let check_hash label expected actual =
  Alcotest.(check string) label (Hash.to_hex expected) (Hash.to_hex actual)

let contains text needle =
  let text_length = String.length text
  and needle_length = String.length needle in
  let rec search index =
    if index + needle_length > text_length then false
    else if String.sub text index needle_length = needle then true
    else search (index + 1)
  in
  needle_length = 0 || search 0

let typed_data () =
  match
    Typed_data.of_string
      {|{
        "types": {
          "EIP712Domain": [{"name":"name","type":"string"}],
          "Ping": [{"name":"value","type":"uint256"}]
        },
        "primaryType": "Ping",
        "domain": {"name": "Signer test"},
        "message": {"value": "42"}
      }|}
  with
  | Ok dynamic -> dynamic
  | Error error ->
      Alcotest.failf "typed data failed to parse: %a" Typed_data.pp_error error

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

let authorization () =
  let signature = Signature.sign (secret private_key) (Keccak.hash "seed") in
  {
    Transaction.chain_id = U256.one;
    address = address "0x000000000000000000000000000000000000beef";
    nonce = u256 "7";
    signature;
  }

let message = "lantern signer round trip"

let test_digest () =
  let unsigned = transaction () in
  let transaction_digest = Transaction.signing_hash unsigned |> Result.get_ok in
  check_hash "transaction digest" transaction_digest
    (Signer.digest (Signer.Transaction unsigned));
  check_hash "message digest" (Message.hash message)
    (Signer.digest (Signer.Message message));
  let dynamic = typed_data () in
  check_hash "typed data digest"
    (Typed_data.hash_dynamic dynamic)
    (Signer.digest (Signer.Typed_data dynamic));
  let authorization = authorization () in
  let authorization_digest =
    Transaction.authorization_hash ~chain_id:authorization.chain_id
      ~address:authorization.address ~nonce:authorization.nonce
    |> Result.get_ok
  in
  check_hash "authorization digest" authorization_digest
    (Signer.digest (Signer.Authorization authorization));
  (* Every payload has a non-empty diagnostic form that does not print data. *)
  List.iter
    (fun payload ->
      Alcotest.(check bool)
        "pp_payload" true
        (String.length (Format.asprintf "%a" Signer.pp_payload payload) > 0))
    [
      Signer.Transaction unsigned;
      Signer.Message message;
      Signer.Typed_data dynamic;
      Signer.Authorization authorization;
    ]

let check_recovered label expected signature digest =
  match Signature.recover_address digest signature with
  | Ok recovered ->
      Alcotest.(check string)
        label (Address.to_hex expected) (Address.to_hex recovered)
  | Error error ->
      Alcotest.failf "%s recovery failed: %a" label Signature.pp_error error

let test_round_trips () =
  let local =
    match Local_signer.of_hex private_key with
    | Ok signer -> signer
    | Error error ->
        Alcotest.failf "local signer failed: %a" Local_signer.pp_error error
  in
  let signer = Local_signer.signer local in
  let expected = Local_signer.address local in
  Alcotest.(check string)
    "signer address" (Address.to_hex expected)
    (Address.to_hex signer.Signer.address);
  let unsigned = transaction () in
  let transaction_signature = signer.sign (Signer.Transaction unsigned) in
  (match transaction_signature with
  | Error error ->
      Alcotest.failf "transaction signing failed: %a" Error.pp error
  | Ok signature -> (
      check_recovered "transaction address" expected signature
        (Signer.digest (Signer.Transaction unsigned));
      match Transaction.sign_with unsigned signature with
      | Error error ->
          Alcotest.failf "transaction attachment failed: %a"
            Transaction.pp_error error
      | Ok signed -> (
          match Transaction.sender signed with
          | Ok sender ->
              Alcotest.(check string)
                "transaction sender" (Address.to_hex expected)
                (Address.to_hex sender)
          | Error error ->
              Alcotest.failf "transaction sender failed: %a"
                Transaction.pp_error error)));
  let message_signature =
    signer.sign (Signer.Message message) |> Result.get_ok
  in
  (match Message.recover message message_signature with
  | Ok recovered ->
      Alcotest.(check string)
        "message address" (Address.to_hex expected) (Address.to_hex recovered)
  | Error error ->
      Alcotest.failf "message recovery failed: %a" Message.pp_error error);
  let dynamic = typed_data () in
  let typed_signature =
    signer.sign (Signer.Typed_data dynamic) |> Result.get_ok
  in
  check_recovered "typed data address" expected typed_signature
    (Signer.digest (Signer.Typed_data dynamic));
  let authorization = authorization () in
  let authorization_signature =
    signer.sign (Signer.Authorization authorization) |> Result.get_ok
  in
  check_recovered "authorization address" expected authorization_signature
    (Signer.digest (Signer.Authorization authorization));
  match
    Transaction.authorization_signer
      { authorization with Transaction.signature = authorization_signature }
  with
  | Ok recovered ->
      Alcotest.(check string)
        "authorization signer" (Address.to_hex expected)
        (Address.to_hex recovered)
  | Error error ->
      Alcotest.failf "authorization recovery failed: %a" Transaction.pp_error
        error

let test_deterministic () =
  let local = Local_signer.of_hex private_key |> Result.get_ok in
  let key = secret private_key in
  let payloads =
    [
      Signer.Transaction (transaction ());
      Signer.Message message;
      Signer.Typed_data (typed_data ());
      Signer.Authorization (authorization ());
    ]
  in
  List.iter
    (fun payload ->
      let first = Local_signer.sign local payload |> Result.get_ok in
      let second = Local_signer.sign local payload |> Result.get_ok in
      Alcotest.(check bool)
        "repeatable signature" true
        (Signature.equal first second);
      let direct = Signature.sign key (Signer.digest payload) in
      Alcotest.(check bool)
        "matches Signature.sign" true
        (Signature.equal first direct))
    payloads

let test_wrong_key () =
  let local = Local_signer.of_hex private_key |> Result.get_ok in
  let expected = Local_signer.address local in
  let other = Signature.address (secret other_private_key) in
  Alcotest.(check bool)
    "different keys have different addresses" false
    (Address.equal expected other);
  let digest = Signer.digest (Signer.Message message) in
  let signature =
    Local_signer.sign local (Signer.Message message) |> Result.get_ok
  in
  let recovered = Signature.recover_address digest signature |> Result.get_ok in
  Alcotest.(check bool)
    "recovers the signing key" true
    (Address.equal recovered expected);
  Alcotest.(check bool)
    "does not recover the wrong key" false
    (Address.equal recovered other);
  Alcotest.(check bool)
    "wrong public key rejects" false
    (Signature.verify
       (Signature.public_key (secret other_private_key))
       digest signature);
  (match Local_signer.of_bytes (String.make 31 '\000') with
  | Error (Local_signer.Invalid_length 31) -> ()
  | _ -> Alcotest.fail "a 31-byte key was accepted");
  (match Local_signer.of_bytes (String.make 32 '\000') with
  | Error (Local_signer.Invalid_secret_key _) -> ()
  | _ -> Alcotest.fail "the zero scalar was accepted");
  match Local_signer.of_hex "0xnothex" with
  | Error (Local_signer.Invalid_secret_key _) -> ()
  | _ -> Alcotest.fail "invalid hex was accepted"

let test_dispose () =
  let local = Local_signer.of_hex private_key |> Result.get_ok in
  let signer = Local_signer.signer local in
  let payload = Signer.Message message in
  Alcotest.(check bool)
    "signs before disposal" true
    (match Local_signer.sign local payload with
    | Ok _ -> true
    | Error _ -> false);
  Alcotest.(check bool) "not disposed" false (Local_signer.is_disposed local);
  Local_signer.dispose local;
  Alcotest.(check bool) "disposed" true (Local_signer.is_disposed local);
  (match Local_signer.sign local payload with
  | Error (Error.Signer _) -> ()
  | _ -> Alcotest.fail "a disposed signer still signs");
  (match signer.Signer.sign payload with
  | Error (Error.Signer _) -> ()
  | _ -> Alcotest.fail "a disposed signer record still signs");
  Local_signer.dispose local;
  let printed = Format.asprintf "%a" Local_signer.pp local in
  Alcotest.(check bool)
    "printer is redacted" false
    (contains printed "4c0883a69102937d")

let test_eip7702_preflight () =
  let local = Local_signer.of_hex private_key |> Result.get_ok in
  let key = secret private_key in
  let delegate = address "0x000000000000000000000000000000000000beef" in
  let wrong_auth =
    Transaction.sign_authorization ~secret_key:key ~chain_id:(u256 "10")
      ~address:delegate ~nonce:U256.zero
    |> Result.get_ok
  in
  let zero_auth =
    Transaction.sign_authorization ~secret_key:key ~chain_id:U256.zero
      ~address:delegate ~nonce:U256.zero
    |> Result.get_ok
  in
  let make_tx auth =
    Transaction.Eip7702
      {
        chain_id = U256.one;
        nonce = U256.zero;
        max_priority_fee_per_gas = u256 "2";
        max_fee_per_gas = u256 "30";
        gas = u256 "45000";
        to_ = delegate;
        value = U256.zero;
        data = "";
        access_list = [];
        authorization_list = [ auth ];
      }
  in
  (match Local_signer.sign local (Signer.Transaction (make_tx wrong_auth)) with
  | Error (Error.Signer reason) ->
      Alcotest.(check bool)
        "names authorization chain id mismatch" true
        (contains reason "authorization chain id")
  | _ ->
      Alcotest.fail "local signer accepted a wrong-chain EIP-7702 authorization");
  (match Local_signer.sign local (Signer.Transaction (make_tx zero_auth)) with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "chain-zero authorization rejected: %a" Error.pp error);
  let kms_calls = ref 0 in
  let kms =
    Kms.signer ~address:(Local_signer.address local) ~sign_der:(fun ~digest:_ ->
        incr kms_calls;
        Error (Error.Signer "unexpected KMS call"))
  in
  match kms.Signer.sign (Signer.Transaction (make_tx wrong_auth)) with
  | Error (Error.Signer _) ->
      Alcotest.(check int) "KMS not called on preflight failure" 0 !kms_calls
  | _ -> Alcotest.fail "KMS signer accepted wrong-chain authorization"

let tests =
  [
    Alcotest.test_case "digest matches encoders" `Quick test_digest;
    Alcotest.test_case "round trips" `Quick test_round_trips;
    Alcotest.test_case "deterministic" `Quick test_deterministic;
    Alcotest.test_case "wrong key" `Quick test_wrong_key;
    Alcotest.test_case "dispose" `Quick test_dispose;
    Alcotest.test_case "EIP-7702 preflight" `Quick test_eip7702_preflight;
  ]
