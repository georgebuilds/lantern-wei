let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let address text =
  match Address.of_string text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid hash %s" text

let bytes_of_hex text =
  match Hex.decode text with
  | Ok bytes -> bytes
  | Error error -> Alcotest.failf "invalid hex: %a" Hex.pp_error error

let signing_key () =
  match
    Signature.secret_key_of_hex
      "0x1234567890123456789012345678901234567890123456789012345678901234"
  with
  | Ok key -> key
  | Error error -> Alcotest.failf "invalid key: %a" Signature.pp_error error

let minimal_bytes (value : U256.t) =
  let bytes = U256.to_be_bytes value in
  let rec first index =
    if index < 32 && bytes.[index] = '\000' then first (index + 1) else index
  in
  let start = first 0 in
  String.sub bytes start (32 - start)

let rlp_uint value = Rlp.String (minimal_bytes value)

let signature_fields signature =
  let parity =
    match Signature.parity signature with
    | Signature.Even -> U256.zero
    | Signature.Odd -> U256.one
  in
  [
    rlp_uint parity;
    rlp_uint (Signature.r signature);
    rlp_uint (Signature.s signature);
  ]

let test_vectors () =
  List.iter
    (fun (vector : Transaction_vectors.transaction) ->
      let bytes = bytes_of_hex vector.raw in
      match Transaction.decode bytes with
      | Error error ->
          Alcotest.failf "%s failed to decode: %a" vector.name
            Transaction.pp_error error
      | Ok signed -> (
          Alcotest.(check string)
            (vector.name ^ " encoding")
            (String.lowercase_ascii vector.raw)
            (Hex.encode (Transaction.encode signed));
          Alcotest.(check string)
            (vector.name ^ " hash")
            (String.lowercase_ascii vector.hash)
            (Hash.to_hex (Transaction.hash signed));
          (match Transaction.signing_hash (Transaction.unsigned signed) with
          | Ok signing_hash ->
              Alcotest.(check string)
                (vector.name ^ " signing hash")
                (String.lowercase_ascii vector.signing_hash)
                (Hash.to_hex signing_hash)
          | Error error ->
              Alcotest.failf "%s signing hash failed: %a" vector.name
                Transaction.pp_error error);
          (match Transaction.sender signed with
          | Ok sender ->
              Alcotest.(check bool)
                (vector.name ^ " sender") true
                (Address.equal sender (address vector.sender))
          | Error error ->
              Alcotest.failf "%s sender failed: %a" vector.name
                Transaction.pp_error error);
          (match (vector.chain_id, Transaction.chain_id signed) with
          | None, None -> ()
          | Some expected, Some actual ->
              Alcotest.(check string)
                (vector.name ^ " chain id")
                expected (U256.to_string actual)
          | _ -> Alcotest.failf "%s chain id differs" vector.name);
          match Transaction.decode (Transaction.encode signed) with
          | Ok decoded ->
              Alcotest.(check string)
                (vector.name ^ " roundtrip")
                (Hex.encode (Transaction.encode signed))
                (Hex.encode (Transaction.encode decoded))
          | Error error ->
              Alcotest.failf "%s roundtrip failed: %a" vector.name
                Transaction.pp_error error))
    Transaction_vectors.transactions

let test_authorizations () =
  let key = signing_key () in
  List.iter
    (fun (vector : Transaction_vectors.authorization_vector) ->
      let chain_id = u256 vector.chain_id in
      let authority = address vector.address in
      let nonce = u256 vector.nonce in
      (match
         Transaction.authorization_hash ~chain_id ~address:authority ~nonce
       with
      | Ok actual ->
          Alcotest.(check string)
            (vector.name ^ " hash")
            (String.lowercase_ascii vector.hash)
            (Hash.to_hex actual)
      | Error error ->
          Alcotest.failf "%s hash failed: %a" vector.name Transaction.pp_error
            error);
      match
        Transaction.sign_authorization ~secret_key:key ~chain_id
          ~address:authority ~nonce
      with
      | Ok authorization -> (
          Alcotest.(check string)
            (vector.name ^ " r")
            (String.lowercase_ascii vector.r)
            (U256.to_hex (Signature.r authorization.signature));
          Alcotest.(check string)
            (vector.name ^ " s")
            (String.lowercase_ascii vector.s)
            (U256.to_hex (Signature.s authorization.signature));
          Alcotest.(check bool)
            (vector.name ^ " parity") true
            (match
               (vector.y_parity, Signature.parity authorization.signature)
             with
            | 0, Signature.Even | 1, Signature.Odd -> true
            | _ -> false);
          match Transaction.authorization_signer authorization with
          | Ok signer ->
              Alcotest.(check bool)
                (vector.name ^ " signer") true
                (Address.equal signer (address vector.signer))
          | Error error ->
              Alcotest.failf "%s signer failed: %a" vector.name
                Transaction.pp_error error)
      | Error error ->
          Alcotest.failf "%s signing failed: %a" vector.name
            Transaction.pp_error error)
    Transaction_vectors.authorizations

let base_legacy =
  {
    Transaction.chain_id = Some U256.one;
    nonce = U256.zero;
    gas_price = U256.one;
    gas = u256 "21000";
    to_ = Some (address "0x000000000000000000000000000000000000dead");
    value = U256.zero;
    data = "";
  }

let test_validation () =
  let check_error expected transaction =
    match Transaction.validate transaction with
    | Error error -> Alcotest.(check bool) "error" true (error = expected)
    | Ok () -> Alcotest.fail "invalid transaction was accepted"
  in
  (match Transaction.validate (Transaction.Legacy base_legacy) with
  | Ok () -> ()
  | Error error ->
      Alcotest.failf "valid transaction rejected: %a" Transaction.pp_error error);
  check_error (Transaction.Integer_too_large "nonce")
    (Transaction.Legacy { base_legacy with nonce = u256 "18446744073709551616" });
  check_error (Transaction.Integer_too_large "gas")
    (Transaction.Legacy { base_legacy with gas = u256 "18446744073709551616" });
  check_error Transaction.Invalid_chain_id
    (Transaction.Legacy { base_legacy with chain_id = Some U256.zero });
  check_error Transaction.Chain_id_too_large
    (Transaction.Legacy
       {
         base_legacy with
         chain_id = Some (U256.of_z (Z.shift_left Z.one 255) |> Result.get_ok);
       });
  let typed =
    {
      Transaction.chain_id = U256.one;
      nonce = U256.zero;
      max_priority_fee_per_gas = u256 "2";
      max_fee_per_gas = U256.one;
      gas = u256 "21000";
      to_ = Some (address "0x000000000000000000000000000000000000dead");
      value = U256.zero;
      data = "";
      access_list = [];
    }
  in
  check_error Transaction.Priority_fee_above_max_fee (Transaction.Eip1559 typed);
  let signature = Signature.sign (signing_key ()) (Keccak.hash "lantern") in
  Alcotest.(check bool)
    "low-s sign_with" true
    (match Transaction.sign_with (Transaction.Legacy base_legacy) signature with
    | Ok _ -> true
    | Error _ -> false);
  let order =
    Z.of_string
      "0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141"
  in
  let high_s =
    U256.of_z (Z.sub order (U256.to_z (Signature.s signature))) |> Result.get_ok
  in
  let high =
    Signature.of_r_s ~r:(Signature.r signature) ~s:high_s
      ~parity:(Signature.parity signature)
    |> Result.get_ok
  in
  (match Transaction.sign_with (Transaction.Legacy base_legacy) high with
  | Error Transaction.High_s -> ()
  | _ -> Alcotest.fail "high-s signature was attached");
  let high_authorization =
    {
      Transaction.chain_id = U256.zero;
      address = address "0x000000000000000000000000000000000000beef";
      nonce = U256.zero;
      signature = high;
    }
  in
  let with_high_authorization =
    Transaction.Eip7702
      {
        chain_id = U256.one;
        nonce = U256.zero;
        max_priority_fee_per_gas = U256.one;
        max_fee_per_gas = U256.one;
        gas = u256 "21000";
        to_ = address "0x000000000000000000000000000000000000dead";
        value = U256.zero;
        data = "";
        access_list = [];
        authorization_list = [ high_authorization ];
      }
  in
  (match Transaction.validate with_high_authorization with
  | Error Transaction.High_s -> ()
  | _ -> Alcotest.fail "high-s authorization was accepted");
  (* Legacy EIP-155 v = 2 * chain_id + 35/36 must fit in uint256. *)
  let max_legacy_chain =
    U256.of_z (Z.sub (Z.shift_left Z.one 255) (Z.of_int 19)) |> Result.get_ok
  in
  let overflow_legacy_chain =
    U256.of_z (Z.sub (Z.shift_left Z.one 255) (Z.of_int 18)) |> Result.get_ok
  in
  let make_legacy chain_id =
    Transaction.Legacy
      {
        chain_id = Some chain_id;
        nonce = U256.zero;
        gas_price = U256.one;
        gas = u256 "21000";
        to_ = Some (address "0x000000000000000000000000000000000000dead");
        value = U256.zero;
        data = "";
      }
  in
  (match Transaction.validate (make_legacy overflow_legacy_chain) with
  | Error Transaction.Chain_id_too_large -> ()
  | _ -> Alcotest.fail "legacy chain_id = 2^255 - 18 should fail validation");
  let boundary_tx = make_legacy max_legacy_chain in
  let boundary_sig =
    Signature.of_r_s ~r:U256.one ~s:U256.one ~parity:Signature.Odd
    |> Result.get_ok
  in
  match Transaction.sign_with boundary_tx boundary_sig with
  | Error error ->
      Alcotest.failf "max legacy chain_id should sign: %a" Transaction.pp_error
        error
  | Ok signed -> (
      let encoded = Transaction.encode signed in
      match Transaction.decode encoded with
      | Ok decoded ->
          Alcotest.(check bool)
            "max legacy chain_id roundtrips" true
            (Transaction.equal_signed signed decoded)
      | Error error ->
          Alcotest.failf "max legacy chain_id failed roundtrip: %a"
            Transaction.pp_error error)

let test_4844 () =
  let vector =
    List.find
      (fun (vector : Transaction_vectors.transaction) ->
        vector.name = "eip4844_two_blobs")
      Transaction_vectors.transactions
  in
  match Transaction.decode (bytes_of_hex vector.raw) with
  | Error error ->
      Alcotest.failf "4844 decode failed: %a" Transaction.pp_error error
  | Ok signed -> (
      let transaction =
        match Transaction.unsigned signed with
        | Transaction.Eip4844 transaction -> transaction
        | _ -> Alcotest.fail "4844 decoded to the wrong variant"
      in
      Alcotest.(check int)
        "blob count" 2
        (List.length transaction.blob_versioned_hashes);
      Alcotest.(check string)
        "blob fee" "5000000000"
        (U256.to_string transaction.max_fee_per_blob_gas);
      Alcotest.(check string)
        "destination" "0x000000000000000000000000000000000000dead"
        (Address.to_hex transaction.to_);
      (* A bare envelope, without a sidecar. *)
      Alcotest.(check int)
        "envelope starts with type 3" 0x03
        (Char.code (Transaction.encode signed).[0]);
      let good = Transaction.unsigned signed in
      (match Transaction.validate good with
      | Ok () -> ()
      | Error error ->
          Alcotest.failf "4844 validation failed: %a" Transaction.pp_error error);
      let empty =
        Transaction.Eip4844 { transaction with blob_versioned_hashes = [] }
      in
      (match Transaction.validate empty with
      | Error Transaction.Empty_blob_hashes -> ()
      | _ -> Alcotest.fail "empty blob list was accepted");
      let bad_version =
        Transaction.Eip4844
          { transaction with blob_versioned_hashes = [ Hash.zero ] }
      in
      match Transaction.validate bad_version with
      | Error (Transaction.Invalid_blob_hash 0) -> ()
      | _ -> Alcotest.fail "unknown blob version was accepted")

let test_7702 () =
  let vector =
    List.find
      (fun (vector : Transaction_vectors.transaction) ->
        vector.name = "eip7702_two_authorizations")
      Transaction_vectors.transactions
  in
  match Transaction.decode (bytes_of_hex vector.raw) with
  | Error error ->
      Alcotest.failf "7702 decode failed: %a" Transaction.pp_error error
  | Ok signed -> (
      match Transaction.unsigned signed with
      | Transaction.Eip7702 transaction -> (
          Alcotest.(check int)
            "authorization count" 2
            (List.length transaction.authorization_list);
          List.iter
            (fun (authorization : Transaction.authorization) ->
              match Transaction.authorization_signer authorization with
              | Ok _ -> ()
              | Error error ->
                  Alcotest.failf "authorization recovery failed: %a"
                    Transaction.pp_error error)
            transaction.authorization_list;
          Alcotest.(check bool)
            "first authorization chain" true
            (U256.equal (List.nth transaction.authorization_list 0).chain_id
               U256.one);
          Alcotest.(check bool)
            "second authorization chain" true
            (U256.equal (List.nth transaction.authorization_list 1).chain_id
               U256.zero);
          let empty =
            Transaction.Eip7702 { transaction with authorization_list = [] }
          in
          (match Transaction.validate empty with
          | Error Transaction.Empty_authorization_list -> ()
          | _ -> Alcotest.fail "empty authorization list was accepted");
          let key = signing_key () in
          let expected_sender = Signature.address key in
          let delegate = address "0x000000000000000000000000000000000000beef" in
          let auth_same_chain =
            Transaction.sign_authorization ~secret_key:key
              ~chain_id:transaction.chain_id ~address:delegate ~nonce:U256.zero
            |> Result.get_ok
          in
          let auth_zero_chain =
            Transaction.sign_authorization ~secret_key:key ~chain_id:U256.zero
              ~address:delegate ~nonce:U256.one
            |> Result.get_ok
          in
          let auth_other_chain =
            Transaction.sign_authorization ~secret_key:key ~chain_id:(u256 "10")
              ~address:delegate ~nonce:(u256 "2")
            |> Result.get_ok
          in
          let valid_for_signing =
            Transaction.Eip7702
              {
                transaction with
                authorization_list = [ auth_same_chain; auth_zero_chain ];
              }
          in
          (match Transaction.validate_for_signing valid_for_signing with
          | Ok () -> ()
          | Error error ->
              Alcotest.failf "valid authorizations rejected: %a"
                Transaction.pp_error error);
          let valid_digest =
            Transaction.signing_hash valid_for_signing |> Result.get_ok
          in
          (match
             Transaction.sign_with valid_for_signing
               (Signature.sign key valid_digest)
           with
          | Ok _ -> ()
          | Error error ->
              Alcotest.failf "sign_with rejected matching/zero chains: %a"
                Transaction.pp_error error);
          let mismatched =
            Transaction.Eip7702
              {
                transaction with
                authorization_list = [ auth_other_chain; auth_zero_chain ];
              }
          in
          (* Consensus envelope rules still allow a wrong-chain authorization,
             because EIP-7702 skips that tuple while executing the envelope. *)
          (match Transaction.validate mismatched with
          | Ok () -> ()
          | Error error ->
              Alcotest.failf "consensus validate rejected envelope: %a"
                Transaction.pp_error error);
          let mismatched_digest =
            Transaction.signing_hash mismatched |> Result.get_ok
          in
          let mismatched_sig = Signature.sign key mismatched_digest in
          (match Transaction.validate_for_signing mismatched with
          | Error
              (Transaction.Authorization_chain_id_mismatch { expected; actual })
            ->
              Alcotest.(check string)
                "expected tx chain"
                (U256.to_string transaction.chain_id)
                (U256.to_string expected);
              Alcotest.(check string)
                "actual auth chain" "10" (U256.to_string actual)
          | _ ->
              Alcotest.fail
                "validate_for_signing accepted wrong-chain authorization");
          (match Transaction.sign_with mismatched mismatched_sig with
          | Error
              (Transaction.Authorization_chain_id_mismatch { expected; actual })
            ->
              Alcotest.(check bool)
                "mismatch error fields" true
                (U256.equal expected transaction.chain_id
                && U256.equal actual (u256 "10"))
          | _ -> Alcotest.fail "sign_with accepted wrong-chain authorization");
          let rlp_auth (auth : Transaction.authorization) =
            Rlp.List
              ([
                 rlp_uint auth.chain_id;
                 Rlp.String (Address.to_bytes auth.address);
                 rlp_uint auth.nonce;
               ]
              @ signature_fields auth.signature)
          in
          let rlp_access (entry : Transaction.access) =
            Rlp.List
              [
                Rlp.String (Address.to_bytes entry.address);
                Rlp.List
                  (List.map
                     (fun key -> Rlp.String (Hash.to_bytes key))
                     entry.storage_keys);
              ]
          in
          let wire_payload =
            Rlp.List
              ([
                 rlp_uint transaction.chain_id;
                 rlp_uint transaction.nonce;
                 rlp_uint transaction.max_priority_fee_per_gas;
                 rlp_uint transaction.max_fee_per_gas;
                 rlp_uint transaction.gas;
                 Rlp.String (Address.to_bytes transaction.to_);
                 rlp_uint transaction.value;
                 Rlp.String transaction.data;
                 Rlp.List (List.map rlp_access transaction.access_list);
                 Rlp.List
                   [ rlp_auth auth_other_chain; rlp_auth auth_zero_chain ];
               ]
              @ signature_fields mismatched_sig)
          in
          let wire_bytes = "\004" ^ Rlp.encode wire_payload in
          match Transaction.decode wire_bytes with
          | Error error ->
              Alcotest.failf
                "consensus decode rejected wrong-chain authorization: %a"
                Transaction.pp_error error
          | Ok decoded -> (
              Alcotest.(check string)
                "wrong-chain authorization roundtrips" (Hex.encode wire_bytes)
                (Hex.encode (Transaction.encode decoded));
              match Transaction.sender decoded with
              | Ok recovered ->
                  Alcotest.(check bool)
                    "sender recovers on wrong-chain authorization envelope" true
                    (Address.equal recovered expected_sender)
              | Error error ->
                  Alcotest.failf "sender failed on decoded envelope: %a"
                    Transaction.pp_error error))
      | _ -> Alcotest.fail "7702 decoded to the wrong variant")

let test_decode_errors () =
  (match Transaction.decode "" with
  | Error Transaction.Empty_transaction -> ()
  | _ -> Alcotest.fail "empty input was accepted");
  (match Transaction.decode "\005" with
  | Error (Transaction.Unsupported_type 5) -> ()
  | _ -> Alcotest.fail "unknown type was accepted");
  (match Transaction.decode "\001\128" with
  | Error (Transaction.Expected_list _) -> ()
  | _ -> Alcotest.fail "typed string was accepted");
  (match Transaction.decode "\192" with
  | Error (Transaction.Wrong_field_count _) -> ()
  | _ -> Alcotest.fail "empty legacy list was accepted");
  let vector =
    List.find
      (fun (vector : Transaction_vectors.transaction) ->
        vector.name = "legacy_pre155")
      Transaction_vectors.transactions
  in
  let fields =
    match Rlp.decode (bytes_of_hex vector.raw) with
    | Ok (Rlp.List fields) -> fields
    | _ -> Alcotest.fail "fixture did not decode as RLP"
  in
  match fields with
  | [ nonce; gas_price; gas; to_; value; data; v; r; s ] -> (
      let order =
        Z.of_string
          "0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141"
      in
      let s_value =
        match s with
        | Rlp.String bytes ->
            U256.of_be_bytes
              (String.make (32 - String.length bytes) '\000' ^ bytes)
            |> Result.get_ok
        | Rlp.List _ -> Alcotest.fail "s is not a string"
      in
      let high_s =
        U256.of_z (Z.sub order (U256.to_z s_value)) |> Result.get_ok
      in
      let v_value =
        match v with
        | Rlp.String bytes -> Char.code bytes.[0]
        | Rlp.List _ -> Alcotest.fail "v is not a string"
      in
      let high_v = if v_value = 27 then 28 else 27 in
      let rebuilt =
        Rlp.encode
          (Rlp.List
             [
               nonce;
               gas_price;
               gas;
               to_;
               value;
               data;
               Rlp.String (String.make 1 (Char.chr high_v));
               r;
               rlp_uint high_s;
             ])
      in
      (match Transaction.decode rebuilt with
      | Error Transaction.High_s -> ()
      | _ -> Alcotest.fail "high-s legacy transaction was accepted");
      (* Missing destination on type 3. *)
      let signature = Signature.sign (signing_key ()) (Keccak.hash "to") in
      let blob_hash = hash ("0x01" ^ String.make 62 '0') in
      let payload =
        Rlp.List
          ([
             rlp_uint U256.one;
             rlp_uint U256.zero;
             rlp_uint U256.one;
             rlp_uint U256.one;
             rlp_uint (u256 "21000");
             Rlp.String "";
             rlp_uint U256.zero;
             Rlp.String "";
             Rlp.List [];
             rlp_uint U256.one;
             Rlp.List [ Rlp.String (Hash.to_bytes blob_hash) ];
           ]
          @ signature_fields signature)
      in
      (match Transaction.decode ("\003" ^ Rlp.encode payload) with
      | Error (Transaction.Missing_to _) -> ()
      | Error error ->
          Alcotest.failf "type-3 without a destination: %a" Transaction.pp_error
            error
      | Ok _ -> Alcotest.fail "type-3 without a destination was accepted");
      (* Empty authorization list on type 4. *)
      let payload =
        Rlp.List
          ([
             rlp_uint U256.one;
             rlp_uint U256.zero;
             rlp_uint U256.one;
             rlp_uint U256.one;
             rlp_uint (u256 "21000");
             Rlp.String
               (Address.to_bytes
                  (address "0x000000000000000000000000000000000000dead"));
             rlp_uint U256.zero;
             Rlp.String "";
             Rlp.List [];
             Rlp.List [];
           ]
          @ signature_fields signature)
      in
      (match Transaction.decode ("\004" ^ Rlp.encode payload) with
      | Error Transaction.Empty_authorization_list -> ()
      | _ -> Alcotest.fail "empty authorization list was accepted");
      match
        Transaction.authorization_hash ~chain_id:U256.zero
          ~address:(address "0x000000000000000000000000000000000000dead")
          ~nonce:(u256 "18446744073709551616")
      with
      | Error Transaction.Authorization_nonce_too_large -> ()
      | _ -> Alcotest.fail "oversized authorization nonce was accepted")
  | _ -> Alcotest.fail "unexpected legacy field count"

(* Conformance runner for the vendored ethereum/tests TransactionTests. *)

let member name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let forks =
  [
    "Prague";
    "Cancun";
    "Shanghai";
    "Paris";
    "London";
    "Berlin";
    "Istanbul";
    "ConstantinopleFix";
    "Constantinople";
    "Byzantium";
    "EIP158";
    "Homestead";
    "EIP150";
    "Frontier";
  ]

let latest_result result =
  List.find_map
    (fun fork ->
      match member fork result with
      | Some (`Assoc _ as value) -> Some (fork, value)
      | _ -> None)
    forks

let fixture_files directory =
  let rec walk directory =
    Sys.readdir directory |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let path = Filename.concat directory name in
        if Sys.is_directory path then walk path
        else if Filename.check_suffix name ".json" then [ path ]
        else [])
  in
  walk directory

let json_of_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () ->
      let length = in_channel_length channel in
      let text = really_input_string channel length in
      Yojson.Safe.from_string text)

let non_structural_exception = function
  | "TransactionException.INTRINSIC_GAS_TOO_LOW" ->
      Some "intrinsic gas is an execution-layer rule"
  | "TransactionException.GASLIMIT_PRICE_PRODUCT_OVERFLOW" ->
      Some "intrinsic cost overflow is an execution-layer rule"
  | _ -> None

let test_conformance () =
  let files = fixture_files "fixtures/transactiontests" in
  let positive = ref 0 in
  let negative = ref 0 in
  let skipped = ref 0 in
  let recovery_rejected = ref 0 in
  let chain_mismatch = ref 0 in
  let skipped_names = ref [] in
  let recovery_names = ref [] in
  let chain_names = ref [] in
  let failures = ref [] in
  let fail message = failures := message :: !failures in
  let check_positive name fork outcome txbytes =
    incr positive;
    let bytes = bytes_of_hex txbytes in
    match Transaction.decode bytes with
    | Error error ->
        fail
          (Format.asprintf "%s (%s): valid fixture rejected: %a" name fork
             Transaction.pp_error error)
    | Ok signed ->
        (match member "hash" outcome with
        | Some (`String expected_hash) ->
            let actual_hash = Hash.to_hex (Transaction.hash signed) in
            if
              not
                (String.equal
                   (String.lowercase_ascii expected_hash)
                   actual_hash)
            then
              fail
                (Format.asprintf "%s (%s): hash %s, expected %s" name fork
                   actual_hash expected_hash)
        | _ -> ());
        (match member "sender" outcome with
        | Some (`String expected_sender) -> (
            match Transaction.sender signed with
            | Error error ->
                fail
                  (Format.asprintf "%s (%s): sender failed: %a" name fork
                     Transaction.pp_error error)
            | Ok sender ->
                if not (Address.equal sender (address expected_sender)) then
                  fail (Format.asprintf "%s (%s): wrong sender" name fork))
        | _ -> ());
        let reencoded = Transaction.encode signed in
        if not (String.equal reencoded bytes) then
          fail (Format.asprintf "%s (%s): re-encoding differs" name fork)
  in
  let check_negative name fork outcome txbytes =
    incr negative;
    match member "exception" outcome with
    | Some (`String exception_) -> (
        match non_structural_exception exception_ with
        | Some reason ->
            incr skipped;
            skipped_names := (name, fork, reason) :: !skipped_names
        | None -> (
            let bytes = bytes_of_hex txbytes in
            match Transaction.decode bytes with
            | Error _ -> ()
            | Ok signed -> (
                match Transaction.sender signed with
                | Error _ ->
                    incr recovery_rejected;
                    recovery_names := (name, fork) :: !recovery_names
                | Ok _ -> (
                    match Transaction.chain_id signed with
                    | Some id
                      when String.equal exception_
                             "TransactionException.INVALID_CHAINID"
                           && not (U256.equal id U256.zero) ->
                        (* TransactionTests use chain id 1; these decode
                           correctly but belong to another network. *)
                        incr chain_mismatch;
                        chain_names := (name, fork) :: !chain_names
                    | _ ->
                        fail
                          (Format.asprintf
                             "%s (%s): invalid fixture accepted (%s)" name fork
                             exception_)))))
    | _ ->
        fail
          (Format.asprintf "%s (%s): result has neither hash nor exception" name
             fork)
  in
  List.iter
    (fun path ->
      match json_of_file path with
      | `Assoc cases ->
          List.iter
            (fun (name, case) ->
              match (member "txbytes" case, member "result" case) with
              | Some (`String txbytes), Some result -> (
                  match latest_result result with
                  | None -> ()
                  | Some (fork, outcome) -> (
                      match member "hash" outcome with
                      | Some (`String _) ->
                          check_positive name fork outcome txbytes
                      | _ -> check_negative name fork outcome txbytes))
              | _ -> ())
            cases
      | _ -> fail (path ^ ": top-level JSON is not an object"))
    files;
  if !failures <> [] then
    Alcotest.failf "%d conformance failure(s):\n%s" (List.length !failures)
      (String.concat "\n" (List.rev !failures));
  Alcotest.(check int) "positive fixtures" 47 !positive;
  Alcotest.(check int) "negative fixtures" 157 !negative;
  Alcotest.(check int) "skipped fixtures" 7 !skipped;
  Alcotest.(check int) "recovery-rejected fixtures" 2 !recovery_rejected;
  Alcotest.(check int) "other-network chain id fixtures" 21 !chain_mismatch;
  match Sys.getenv_opt "WEI_CONFORMANCE_REPORT" with
  | Some path when String.trim path <> "" ->
      let channel = open_out path in
      Fun.protect
        ~finally:(fun () -> close_out channel)
        (fun () ->
          let print_group label entries =
            Printf.fprintf channel "%s (%d):\n" label (List.length entries);
            List.iter
              (fun (name, fork, reason) ->
                Printf.fprintf channel "  %s [%s]: %s\n" name fork reason)
              (List.rev entries)
          in
          print_group "skipped" !skipped_names;
          print_group "recovery-rejected"
            (List.map (fun (name, fork) -> (name, fork, "")) !recovery_names);
          print_group "other-network chain id"
            (List.map (fun (name, fork) -> (name, fork, "")) !chain_names))
  | Some _ | None -> ()

let tests =
  [
    Alcotest.test_case "ethers vectors" `Quick test_vectors;
    Alcotest.test_case "authorizations" `Quick test_authorizations;
    Alcotest.test_case "validation" `Quick test_validation;
    Alcotest.test_case "EIP-4844 envelope" `Quick test_4844;
    Alcotest.test_case "EIP-7702" `Quick test_7702;
    Alcotest.test_case "decode errors" `Quick test_decode_errors;
    Alcotest.test_case "ethereum/tests conformance" `Quick test_conformance;
  ]
