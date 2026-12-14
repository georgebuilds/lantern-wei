open Wei

let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

let request_field body name =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let request_id body =
  match request_field body "id" with Some id -> id | None -> `Null

let request_method body =
  match request_field body "method" with
  | Some (`String method_) -> method_
  | _ -> Alcotest.fail "the mock received a request without a method"

let request_params body =
  match request_field body "params" with
  | Some (`List params) -> params
  | _ -> []

let result body value =
  `Assoc
    [ ("jsonrpc", `String "2.0"); ("id", request_id body); ("result", value) ]
  |> Yojson.Safe.to_string

let error body code message data =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", request_id body);
      ( "error",
        `Assoc
          [
            ("code", `Int code);
            ("message", `String message);
            ("data", `String data);
          ] );
    ]
  |> Yojson.Safe.to_string

let mock handler =
  Wei_eio.Transport.of_fun ~name:"mock" (fun body ->
      if String.equal (request_method body) "eth_chainId" then
        Ok (result body (`String "0x1"))
      else Ok (handler body))

let contract = address "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed"
let digest = hash ("0x" ^ String.make 64 'a')
let signature = String.make 65 '\001'

let expected_call =
  match
    Abi.encode_call ~selector:"\x16\x26\xba\x7e"
      Abi.[ Fixed_bytes 32; Bytes ]
      (Hash.to_bytes digest) signature
  with
  | Ok data -> data
  | Error error -> Alcotest.failf "encode: %a" Abi.pp_error error

let test_literal_selector () =
  Alcotest.(check string)
    "the selector is the four raw bytes 0x1626ba7e" "0x1626ba7e"
    (Hex.encode (String.sub expected_call 0 4));
  Alcotest.(check bool)
    "the calldata does not start with the ASCII string 0x1626ba7e" false
    (String.length expected_call >= 10
    && String.equal (String.sub expected_call 0 10) "0x1626ba7e")

let call_data body =
  match request_params body with
  | `Assoc fields :: _ -> (
      match List.assoc_opt "data" fields with
      | Some (`String data) -> data
      | _ -> Alcotest.fail "the call has no data")
  | _ -> Alcotest.fail "the call has no parameters"

let test_magic_value () =
  let seen = ref None in
  let transport =
    mock (fun body ->
        seen := Some (call_data body);
        result body (`String ("0x1626ba7e" ^ String.make 56 '0')))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider ->
      (match
         Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
       with
      | Ok true -> ()
      | Ok false ->
          Alcotest.fail
            "a 32-byte magic value followed by zero padding should be accepted"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error);
      Alcotest.(check (option string))
        "calldata"
        (Some (Hex.encode expected_call))
        !seen

let test_echoed_input () =
  let transport = mock (fun body -> result body (`String (call_data body))) in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true ->
          Alcotest.fail
            "echoed calldata longer than 32 bytes must not be accepted"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error)

let test_nonzero_padding () =
  let transport =
    mock (fun body -> result body (`String ("0x1626ba7e" ^ String.make 56 'f')))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true ->
          Alcotest.fail "a magic value with non-zero padding must be rejected"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error)

let test_short_magic () =
  let transport = mock (fun body -> result body (`String "0x1626ba7e")) in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true -> Alcotest.fail "a four-byte return value must not be accepted"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error)

let test_other_value () =
  let transport =
    mock (fun body -> result body (`String ("0x" ^ String.make 64 '0')))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true -> Alcotest.fail "a zero return value must be rejected"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error)

let test_revert_is_false () =
  let transport = mock (fun body -> error body 3 "execution reverted" "0x") in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true -> Alcotest.fail "a revert must be false"
      | Error error ->
          Alcotest.failf "a revert must not be a transport error: %a" Error.pp
            error)

let test_transport_error () =
  let transport =
    Wei_eio.Transport.of_fun ~name:"mock" (fun body ->
        if String.equal (request_method body) "eth_chainId" then
          Ok (result body (`String "0x1"))
        else Error Wei.Error.Timeout)
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok _ -> Alcotest.fail "a transport error must propagate"
      | Error error -> (
          match error with
          | Error.Transport _ -> ()
          | _ -> Alcotest.failf "unexpected error: %a" Error.pp error))

let test_siwe_optional_hex_prefix () =
  let secret =
    Signature.secret_key_of_hex
      "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"
    |> Result.get_ok
  in
  let signer_address = Signature.address secret in
  let message =
    Siwe.make ~domain:"example.com" ~address:signer_address
      ~uri:"https://example.com/login" ~chain_id:U256.one ~nonce:"abcd1234"
      ~issued_at:"2025-01-01T00:00:00Z" ()
    |> Result.get_ok
  in
  let signed = Siwe.sign secret message in
  let prefixed = Hex.encode (Signature.to_bytes signed) in
  let bare = String.sub prefixed 2 (String.length prefixed - 2) in
  let upper = "0X" ^ bare in
  let expectation : Wei_eio.Siwe.expectation =
    {
      domain = "example.com";
      uri = "https://example.com/login";
      chain_id = U256.one;
      nonce = "abcd1234";
      issued_after = 1735689590.0;
      now = 1735689610.0;
      skew_s = 60.0;
    }
  in
  List.iter
    (fun (label, sig_hex) ->
      match Wei_eio.Siwe.verify message ~signature:sig_hex expectation with
      | Ok () -> ()
      | Error error ->
          Alcotest.failf "%s signature rejected: %a" label Wei_eio.Siwe.pp_error
            error)
    [ ("0x-prefixed", prefixed); ("unprefixed", bare); ("0X-prefixed", upper) ]

let () =
  Alcotest.run "wei_eio_signature"
    [
      ( "eip1271",
        [
          Alcotest.test_case "literal selector" `Quick test_literal_selector;
          Alcotest.test_case "magic value" `Quick test_magic_value;
          Alcotest.test_case "echoed input" `Quick test_echoed_input;
          Alcotest.test_case "non-zero padding" `Quick test_nonzero_padding;
          Alcotest.test_case "short magic value" `Quick test_short_magic;
          Alcotest.test_case "other return value" `Quick test_other_value;
          Alcotest.test_case "revert is false" `Quick test_revert_is_false;
          Alcotest.test_case "transport error" `Quick test_transport_error;
        ] );
      ( "siwe",
        [
          Alcotest.test_case "optional 0x prefix" `Quick
            test_siwe_optional_hex_prefix;
        ] );
    ]
