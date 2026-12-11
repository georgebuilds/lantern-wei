module Keystore = Wei_keystore.Keystore

let private_key =
  "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"

let password = "testpassword"

let secret text =
  match Signature.secret_key_of_hex text with
  | Ok key -> key
  | Error error ->
      Alcotest.failf "invalid secret key: %a" Signature.pp_error error

let address text =
  match Address.of_string text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let json_of_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () ->
      let length = in_channel_length channel in
      really_input_string channel length |> Yojson.Safe.from_string)

let string_member name = function
  | `Assoc fields -> (
      match List.assoc_opt name fields with
      | Some (`String value) -> value
      | _ -> Alcotest.failf "missing string member %s" name)
  | _ -> Alcotest.failf "expected an object with %s" name

let rec modify_field name f = function
  | `Assoc fields ->
      `Assoc
        (List.map
           (fun (key, value) ->
             if String.equal key name then (key, f value)
             else (key, modify_field name f value))
           fields)
  | `List values -> `List (List.map (modify_field name f) values)
  | value -> value

let rec remove_field name = function
  | `Assoc fields ->
      `Assoc
        (List.filter_map
           (fun (key, value) ->
             if String.equal key name then None
             else Some (key, remove_field name value))
           fields)
  | `List values -> `List (List.map (remove_field name) values)
  | value -> value

let flip_first text =
  if String.length text = 0 then text
  else
    let first = if text.[0] = '0' then '1' else '0' in
    String.make 1 first ^ String.sub text 1 (String.length text - 1)

let set_string name value = modify_field name (fun _ -> `String value)

let expect_error label expected = function
  | Error error when error = expected -> ()
  | Error error ->
      Alcotest.failf "%s: wrong error: %a" label Keystore.pp_error error
  | Ok _ -> Alcotest.failf "%s: accepted" label

let expect_any_error label = function
  | Error _ -> ()
  | Ok _ -> Alcotest.failf "%s: accepted" label

let keystore_json ~n ~r ~p =
  Printf.sprintf
    {|{"version":3,"crypto":{"cipher":"aes-128-ctr","cipherparams":{"iv":"%s"},"ciphertext":"%s","kdf":"scrypt","kdfparams":{"n":%d,"r":%d,"p":%d,"dklen":32,"salt":"00"},"mac":"%s"}}|}
    (String.make 32 '0') (String.make 64 '0') n r p (String.make 64 '0')

let test_scrypt_parallel_memory () =
  (match Keystore.of_string (keystore_json ~n:262144 ~r:8 ~p:1) with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "the common geth scrypt parameters were rejected: %a"
        Keystore.pp_error error);
  let started = Sys.time () in
  (match Keystore.of_string (keystore_json ~n:2 ~r:(1 lsl 20) ~p:15) with
  | Error (Keystore.Unsupported_kdf_params { kdf = "scrypt"; reason = _ }) -> ()
  | Error error ->
      Alcotest.failf "n=2, r=2^20, p=15: unexpected error: %a" Keystore.pp_error
        error
  | Ok _ ->
      Alcotest.fail
        "n=2, r=2^20, p=15 was accepted even though 128*r*p is 1920 MiB");
  Alcotest.(check bool)
    "the rejection happens during parsing, before any KDF work" true
    (Sys.time () -. started < 1.0)

let test_vectors () =
  let fixture = json_of_file "fixtures/keystoretests/basic_tests.json" in
  match fixture with
  | `Assoc entries ->
      List.iter
        (fun (name, entry) ->
          let keystore_json = Yojson.Safe.Util.member "json" entry in
          let text = Yojson.Safe.to_string keystore_json in
          let entry_password = string_member "password" entry in
          let private_hex = string_member "priv" entry in
          match Keystore.of_string text with
          | Error error ->
              Alcotest.failf "%s: parse failed: %a" name Keystore.pp_error error
          | Ok keystore -> (
              Alcotest.(check int)
                (name ^ " version") 3
                (Keystore.version keystore);
              let expected = Signature.address (secret private_hex) in
              (match Keystore.address keystore with
              | Some stored ->
                  Alcotest.(check string)
                    (name ^ " stored address") (Address.to_hex expected)
                    (Address.to_hex stored)
              | None -> ());
              (match Keystore.decrypt keystore ~password:entry_password with
              | Error error ->
                  Alcotest.failf "%s: decrypt failed: %a" name Keystore.pp_error
                    error
              | Ok signer ->
                  Alcotest.(check string)
                    (name ^ " decrypted address")
                    (Address.to_hex expected)
                    (Address.to_hex (Local_signer.address signer));
                  Local_signer.dispose signer);
              let rewritten = Keystore.to_string keystore in
              match Keystore.of_string rewritten with
              | Error error ->
                  Alcotest.failf "%s: rewritten parse failed: %a" name
                    Keystore.pp_error error
              | Ok reparsed -> (
                  match Keystore.decrypt reparsed ~password:entry_password with
                  | Error error ->
                      Alcotest.failf "%s: rewritten decrypt failed: %a" name
                        Keystore.pp_error error
                  | Ok signer ->
                      Alcotest.(check string)
                        (name ^ " rewritten address")
                        (Address.to_hex expected)
                        (Address.to_hex (Local_signer.address signer));
                      Local_signer.dispose signer)))
        entries
  | _ -> Alcotest.fail "the keystore fixture is not an object"

let test_wrong_password () =
  let fixture = json_of_file "fixtures/keystoretests/basic_tests.json" in
  let entry = Yojson.Safe.Util.member "test1" fixture in
  let keystore =
    Yojson.Safe.Util.member "json" entry
    |> Yojson.Safe.to_string |> Keystore.of_string |> Result.get_ok
  in
  expect_error "wrong password" Keystore.Wrong_password
    (Keystore.decrypt keystore ~password:"not the password");
  Alcotest.(check bool)
    "error printer" true
    (String.length
       (Format.asprintf "%a" Keystore.pp_error Keystore.Wrong_password)
    > 0)

let test_tampering () =
  let fixture = json_of_file "fixtures/keystoretests/basic_tests.json" in
  let entry = Yojson.Safe.Util.member "test1" fixture in
  let original = Yojson.Safe.Util.member "json" entry in
  let parse json = Keystore.of_string (Yojson.Safe.to_string json) in
  let tampered_mac =
    modify_field "mac"
      (fun value ->
        match value with
        | `String text -> `String (flip_first text)
        | _ -> value)
      original
    |> parse |> Result.get_ok
  in
  expect_error "tampered MAC" Keystore.Wrong_password
    (Keystore.decrypt tampered_mac ~password);
  let tampered_ciphertext =
    modify_field "ciphertext"
      (fun value ->
        match value with
        | `String text -> `String (flip_first text)
        | _ -> value)
      original
    |> parse |> Result.get_ok
  in
  expect_error "tampered ciphertext" Keystore.Wrong_password
    (Keystore.decrypt tampered_ciphertext ~password);
  let stored_address_entry = Yojson.Safe.Util.member "mycrypto" fixture in
  let stored_address_json =
    Yojson.Safe.Util.member "json" stored_address_entry
  in
  let tampered_address =
    set_string "address" "0000000000000000000000000000000000000001"
      stored_address_json
    |> parse |> Result.get_ok
  in
  expect_any_error "tampered address"
    (Keystore.decrypt tampered_address
       ~password:(string_member "password" stored_address_entry))

let test_unsupported () =
  let fixture = json_of_file "fixtures/keystoretests/basic_tests.json" in
  let entry = Yojson.Safe.Util.member "test1" fixture in
  let original = Yojson.Safe.Util.member "json" entry in
  let scrypt_entry = Yojson.Safe.Util.member "test2" fixture in
  let scrypt_original = Yojson.Safe.Util.member "json" scrypt_entry in
  let parse json = Keystore.of_string (Yojson.Safe.to_string json) in
  expect_error "version" (Keystore.Unsupported_version 4)
    (parse (modify_field "version" (fun _ -> `Int 4) original));
  expect_error "cipher" (Keystore.Unsupported_cipher "aes-256-gcm")
    (parse (set_string "cipher" "aes-256-gcm" original));
  expect_error "kdf" (Keystore.Unsupported_kdf "argon2")
    (parse (set_string "kdf" "argon2" original));
  expect_error "prf" (Keystore.Unsupported_prf "hmac-sha512")
    (parse (set_string "prf" "hmac-sha512" original));
  expect_any_error "scrypt n"
    (parse (modify_field "n" (fun _ -> `Int 1000) scrypt_original));
  expect_any_error "scrypt dklen"
    (parse (modify_field "dklen" (fun _ -> `Int 16) scrypt_original));
  expect_any_error "scrypt memory"
    (parse (modify_field "n" (fun _ -> `Int (1 lsl 24)) scrypt_original));
  expect_any_error "pbkdf2 c"
    (parse
       (set_string "kdf" "pbkdf2" original |> modify_field "c" (fun _ -> `Int 0)));
  expect_error "missing mac" (Keystore.Missing_field "crypto.mac")
    (parse (remove_field "mac" original));
  expect_any_error "odd mac" (parse (set_string "mac" "abcd" original))

let test_round_trip () =
  let key = secret private_key in
  let expected = Signature.address key in
  let iv = String.make 16 '\002' in
  let round_trip name kdf =
    match Keystore.encrypt ~id:"test-id" ~password ~kdf ~iv key with
    | Error error ->
        Alcotest.failf "%s: encrypt failed: %a" name Keystore.pp_error error
    | Ok keystore ->
        Alcotest.(check int) (name ^ " version") 3 (Keystore.version keystore);
        (match Keystore.id keystore with
        | Some id -> Alcotest.(check string) (name ^ " id") "test-id" id
        | None -> Alcotest.failf "%s: no id" name);
        (match Keystore.address keystore with
        | Some stored ->
            Alcotest.(check string)
              (name ^ " address") (Address.to_hex expected)
              (Address.to_hex stored)
        | None -> Alcotest.failf "%s: no address" name);
        let crypto = Keystore.crypto keystore in
        Alcotest.(check int)
          (name ^ " ciphertext") 32
          (String.length crypto.ciphertext);
        Alcotest.(check int) (name ^ " mac") 32 (String.length crypto.mac);
        Alcotest.(check int)
          (name ^ " iv") 16
          (String.length crypto.cipherparams.iv);
        let text = Keystore.to_string keystore in
        let parsed =
          match Keystore.of_string text with
          | Ok parsed -> parsed
          | Error error ->
              Alcotest.failf "%s: parse failed: %a" name Keystore.pp_error error
        in
        (match Keystore.decrypt parsed ~password with
        | Error error ->
            Alcotest.failf "%s: decrypt failed: %a" name Keystore.pp_error error
        | Ok signer ->
            Alcotest.(check string)
              (name ^ " decrypted address")
              (Address.to_hex expected)
              (Address.to_hex (Local_signer.address signer));
            let payload = Signer.Message ("keystore " ^ name) in
            (match Local_signer.sign signer payload with
            | Error error ->
                Alcotest.failf "%s: signing failed: %a" name Error.pp error
            | Ok signature -> (
                match
                  Signature.recover_address (Signer.digest payload) signature
                with
                | Ok recovered ->
                    Alcotest.(check string)
                      (name ^ " signature address")
                      (Address.to_hex expected) (Address.to_hex recovered)
                | Error error ->
                    Alcotest.failf "%s: recovery failed: %a" name
                      Signature.pp_error error));
            Local_signer.dispose signer);
        expect_error (name ^ " wrong password") Keystore.Wrong_password
          (Keystore.decrypt parsed ~password:(password ^ "x"))
  in
  round_trip "scrypt"
    (Keystore.scrypt_params ~n:1024 ~r:8 ~p:1 ~salt:(String.make 32 '\001') ());
  round_trip "pbkdf2"
    (Keystore.pbkdf2_params ~c:1024 ~salt:(String.make 32 '\003') ())

let test_crypto_spelling () =
  let fixture = json_of_file "fixtures/keystoretests/basic_tests.json" in
  let entry = Yojson.Safe.Util.member "test1" fixture in
  let original = Yojson.Safe.Util.member "json" entry in
  let renamed =
    match original with
    | `Assoc fields ->
        `Assoc
          (List.map
             (fun (key, value) ->
               if String.equal key "crypto" then ("Crypto", value)
               else (key, value))
             fields)
    | value -> value
  in
  let keystore =
    Keystore.of_string (Yojson.Safe.to_string renamed) |> Result.get_ok
  in
  let signer =
    Keystore.decrypt keystore ~password:(string_member "password" entry)
    |> Result.get_ok
  in
  Alcotest.(check string)
    "Crypto spelling"
    (Address.to_hex (Signature.address (secret (string_member "priv" entry))))
    (Address.to_hex (Local_signer.address signer));
  Local_signer.dispose signer

let test_limits () =
  let key = secret private_key in
  let iv = String.make 16 '\004' in
  let kdf =
    Keystore.scrypt_params ~n:1024 ~r:8 ~p:1 ~salt:(String.make 32 '\005') ()
  in
  expect_any_error "short IV" (Keystore.encrypt ~password ~kdf ~iv:"short" key);
  expect_any_error "memory limit"
    (Keystore.encrypt
       ~limits:{ Keystore.default_limits with max_kdf_memory = 1024 }
       ~password ~kdf ~iv key);
  let keystore = Keystore.encrypt ~password ~kdf ~iv key |> Result.get_ok in
  let text = Keystore.to_string keystore in
  expect_any_error "byte limit"
    (Keystore.of_string
       ~limits:{ Keystore.default_limits with max_bytes = 16 }
       text);
  expect_any_error "depth limit"
    (Keystore.of_string
       ~limits:{ Keystore.default_limits with max_depth = 1 }
       text);
  Alcotest.(check bool)
    "negative limits raise" true
    (try
       ignore
         (Keystore.of_string
            ~limits:{ Keystore.default_limits with max_bytes = -1 }
            text);
       false
     with Invalid_argument _ -> true)

let tests =
  [
    Alcotest.test_case "published vectors" `Slow test_vectors;
    Alcotest.test_case "wrong password" `Slow test_wrong_password;
    Alcotest.test_case "tampering" `Slow test_tampering;
    Alcotest.test_case "unsupported" `Quick test_unsupported;
    Alcotest.test_case "Crypto spelling" `Slow test_crypto_spelling;
    Alcotest.test_case "round trip" `Slow test_round_trip;
    Alcotest.test_case "limits" `Quick test_limits;
    Alcotest.test_case "scrypt r * p memory" `Quick test_scrypt_parallel_memory;
  ]
