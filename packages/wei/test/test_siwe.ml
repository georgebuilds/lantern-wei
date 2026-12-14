let message =
  {|service.org wants you to sign in with your Ethereum account:
0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2

I accept the ServiceOrg Terms of Service: https://service.org/tos

URI: https://service.org/login
Version: 1
Chain ID: 1
Nonce: 32891756
Issued At: 2021-09-30T16:25:24Z
Resources:
- ipfs://bafybeiemxf5abjwjbikoz4mc3a3dla6ual3jsgpdr4cjr3oz3evfyavhwq/
- https://example.com/my-web2-claim.json|}

let key =
  match
    Signature.secret_key_of_hex
      "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"
  with
  | Ok key -> key
  | Error error -> Alcotest.failf "invalid key: %a" Signature.pp_error error

let signer = Signature.address key

let options_text =
  String.concat "\n"
    [
      "example.com wants you to sign in with your Ethereum account:";
      Address.to_checksum signer;
      "";
      "";
      "URI: https://example.com/login";
      "Version: 1";
      "Chain ID: 1";
      "Nonce: abcdefgh";
      "Issued At: 2026-01-02T03:04:05Z";
      "Expiration Time: 2026-01-02T04:04:05Z";
      "Not Before: 2026-01-02T03:00:00Z";
      "Request ID: req-1";
    ]

let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let address text =
  match Address.of_string text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let make ?scheme ~domain ~address ~uri ~chain_id ~nonce ~issued_at ?statement
    ?expiration_time ?not_before ?request_id ?resources () =
  match
    Siwe.make ?scheme ~domain ~address ?statement ~uri ~chain_id ~nonce
      ~issued_at ?expiration_time ?not_before ?request_id ?resources ()
  with
  | Ok message -> message
  | Error error -> Alcotest.failf "make failed: %a" Siwe.pp_error error

let test_reference () =
  match Siwe.parse message with
  | Error error ->
      Alcotest.failf "reference message failed: %a" Siwe.pp_error error
  | Ok parsed ->
      Alcotest.(check bool)
        "roundtrip" true
        (String.equal message (Siwe.to_string parsed));
      Alcotest.(check (option string)) "scheme" None (Siwe.scheme parsed);
      Alcotest.(check string) "domain" "service.org" (Siwe.domain parsed);
      Alcotest.(check string)
        "address" "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2"
        (Address.to_checksum (Siwe.address parsed));
      Alcotest.(check (option string))
        "statement"
        (Some
           "I accept the ServiceOrg Terms of Service: https://service.org/tos")
        (Siwe.statement parsed);
      Alcotest.(check string) "version" "1" (Siwe.version parsed);
      Alcotest.(check string)
        "chain id" "1"
        (U256.to_string (Siwe.chain_id parsed));
      Alcotest.(check string) "nonce" "32891756" (Siwe.nonce parsed);
      Alcotest.(check int) "resources" 2 (List.length (Siwe.resources parsed));
      Alcotest.(check string)
        "digest"
        "0x490d2a83c739dc9b701942eff5a29d8dff2fc7ae065f471683141702708041d3"
        (Hash.to_hex (Siwe.hash parsed));
      Alcotest.(check bool)
        "equal" true
        (Siwe.equal parsed (Siwe.parse message |> Result.get_ok));
      Alcotest.(check string) "pp" message (Format.asprintf "%a" Siwe.pp parsed)

let test_scheme () =
  let text =
    String.concat ""
      [
        "https://service.org wants you to sign in with your Ethereum account:\n";
        "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2\n\n\n";
        "URI: https://service.org/login\n";
        "Version: 1\n";
        "Chain ID: 1\n";
        "Nonce: 32891756\n";
        "Issued At: 2021-09-30T16:25:24Z";
      ]
  in
  match Siwe.parse text with
  | Error error ->
      Alcotest.failf "scheme message failed: %a" Siwe.pp_error error
  | Ok parsed ->
      Alcotest.(check (option string))
        "scheme" (Some "https") (Siwe.scheme parsed);
      Alcotest.(check bool)
        "roundtrip" true
        (String.equal text (Siwe.to_string parsed))

let test_options () =
  let value =
    make ~domain:"example.com"
      ~address:(address (Address.to_checksum signer))
      ~uri:"https://example.com/login" ~chain_id:(u256 "11155111")
      ~nonce:"abcdefgh" ~issued_at:"2026-01-02T03:04:05Z"
      ~expiration_time:"2026-01-02T04:04:05Z" ~not_before:"2026-01-02T03:00:00Z"
      ~request_id:"req-1"
      ~resources:[ "https://example.com/a"; "ipfs://bafy" ]
      ()
  in
  let text = Siwe.to_string value in
  (match Siwe.parse text with
  | Error error ->
      Alcotest.failf "options message failed: %a" Siwe.pp_error error
  | Ok parsed ->
      Alcotest.(check bool)
        "roundtrip" true
        (String.equal text (Siwe.to_string parsed));
      Alcotest.(check (option string))
        "expiration" (Some "2026-01-02T04:04:05Z")
        (Siwe.expiration_time parsed);
      Alcotest.(check (option string))
        "request id" (Some "req-1") (Siwe.request_id parsed));
  let signature = Siwe.sign key value in
  match Siwe.verify value signature with
  | Ok () -> ()
  | Error error -> Alcotest.failf "verify failed: %a" Siwe.pp_error error

let test_verify () =
  let value =
    make ~domain:"example.com" ~address:signer ~uri:"https://example.com/login"
      ~chain_id:U256.one ~nonce:"abcdefgh" ~issued_at:"2026-01-02T03:04:05Z"
      ~statement:"Sign in" ()
  in
  let signature = Siwe.sign key value in
  (match Siwe.verify value signature with
  | Ok () -> ()
  | Error error -> Alcotest.failf "verify failed: %a" Siwe.pp_error error);
  let reference = Siwe.parse message |> Result.get_ok in
  match Siwe.verify reference signature with
  | Error (Siwe.Wrong_signer _) -> ()
  | _ -> Alcotest.fail "wrong signer was accepted"

let test_errors () =
  let check expected text =
    match Siwe.parse text with
    | Error error ->
        if not (error = expected) then
          Alcotest.failf "wrong error: %a" Siwe.pp_error error
    | Ok _ -> Alcotest.fail "invalid SIWE message was accepted"
  in
  let replace prefix replacement =
    String.split_on_char '\n' message
    |> List.map (fun line ->
        if
          String.length line >= String.length prefix
          && String.sub line 0 (String.length prefix) = prefix
        then replacement
        else line)
    |> String.concat "\n"
  in
  check Siwe.Invalid_version (replace "Version: " "Version: 2");
  check Siwe.Invalid_nonce (replace "Nonce: " "Nonce: short");
  check (Siwe.Invalid_timestamp "Issued At")
    (replace "Issued At: " "Issued At: 2021-13-30T16:25:24Z");
  check Siwe.Invalid_address
    (String.split_on_char '\n' message
    |> List.map (fun line ->
        if String.equal line "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2" then
          String.lowercase_ascii line
        else line)
    |> String.concat "\n");
  check (Siwe.Missing_field "URI")
    (String.concat "\n"
       [
         "service.org wants you to sign in with your Ethereum account:";
         "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2";
         "";
         "";
         "Version: 1";
       ]);
  check (Siwe.Missing_field "Issued At")
    (String.concat "\n"
       [
         "service.org wants you to sign in with your Ethereum account:";
         "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2";
         "";
         "";
         "URI: https://service.org/login";
         "Version: 1";
         "Chain ID: 1";
         "Nonce: 32891756";
       ]);
  check (Siwe.Unexpected_line 14) (message ^ "\n");
  let lines = String.split_on_char '\n' options_text in
  let swap first second =
    List.map
      (fun line ->
        if String.equal line first then second
        else if String.equal line second then first
        else line)
      lines
  in
  check (Siwe.Out_of_order "Expiration Time")
    (String.concat "\n"
       (swap "Expiration Time: 2026-01-02T04:04:05Z"
          "Not Before: 2026-01-02T03:00:00Z"));
  let duplicate =
    List.concat_map
      (fun line ->
        if String.equal line "Request ID: req-1" then
          [ line; "Request ID: req-2" ]
        else [ line ])
      lines
    |> String.concat "\n"
  in
  check (Siwe.Duplicate_field "Request ID") duplicate;
  let duplicate_earlier =
    List.concat_map
      (fun line ->
        if String.equal line "Request ID: req-1" then
          [ line; "Expiration Time: 2026-01-02T05:04:05Z" ]
        else [ line ])
      lines
    |> String.concat "\n"
  in
  check (Siwe.Duplicate_field "Expiration Time") duplicate_earlier;
  let duplicate_resources =
    List.concat_map
      (fun line ->
        if String.equal line "Request ID: req-1" then
          [ line; "Resources:"; "- https://example.com/a"; "Resources:" ]
        else [ line ])
      lines
    |> String.concat "\n"
  in
  check (Siwe.Duplicate_field "Resources") duplicate_resources;
  check Siwe.Invalid_first_line
    (String.map
       (fun character -> if character = '\n' then '\r' else character)
       message);
  check Siwe.Invalid_statement
    (String.concat "\n"
       [
         "service.org wants you to sign in with your Ethereum account:";
         "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2";
         "";
         "a statement with a tab\tinside";
         "";
         "URI: https://service.org/login";
         "Version: 1";
         "Chain ID: 1";
         "Nonce: 32891756";
         "Issued At: 2021-09-30T16:25:24Z";
       ]);
  (match
     Siwe.parse ~limits:{ Siwe.default_limits with max_bytes = 8 } message
   with
  | Error Siwe.Too_large -> ()
  | _ -> Alcotest.fail "max_bytes was not enforced");
  match
    Siwe.parse ~limits:{ Siwe.default_limits with max_nonce_length = 4 } message
  with
  | Error Siwe.Invalid_nonce -> ()
  | _ -> Alcotest.fail "max_nonce_length was not enforced"

let test_make_errors () =
  let base =
    ( "example.com",
      address (Address.to_checksum signer),
      "https://example.com/login",
      U256.one,
      "abcdefgh",
      "2026-01-02T03:04:05Z" )
  in
  let check expected ~domain ~address ~uri ~chain_id ~nonce ~issued_at =
    match Siwe.make ~domain ~address ~uri ~chain_id ~nonce ~issued_at () with
    | Error error -> Alcotest.(check bool) "error" true (error = expected)
    | Ok _ -> Alcotest.fail "invalid message was constructed"
  in
  let domain, address, uri, chain_id, nonce, issued_at = base in
  check Siwe.Invalid_chain_id ~domain ~address ~uri ~chain_id:U256.zero ~nonce
    ~issued_at;
  check Siwe.Invalid_domain ~domain:"https://example.com" ~address ~uri
    ~chain_id ~nonce ~issued_at;
  check Siwe.Invalid_domain ~domain:"[evil.com/path?x=1 @foo]" ~address ~uri
    ~chain_id ~nonce ~issued_at;
  check Siwe.Invalid_domain ~domain:"[not-ipv6]" ~address ~uri ~chain_id ~nonce
    ~issued_at;
  check Siwe.Invalid_domain ~domain:"[1::2::3]" ~address ~uri ~chain_id ~nonce
    ~issued_at;
  check Siwe.Invalid_domain ~domain:"[2001:db8::999.0.0.1]" ~address ~uri
    ~chain_id ~nonce ~issued_at;
  (match
     Siwe.make ~domain:"[::1]:3000" ~address ~uri ~chain_id ~nonce ~issued_at ()
   with
  | Ok parsed ->
      Alcotest.(check string)
        "IPv6 literal accepted" "[::1]:3000" (Siwe.domain parsed)
  | Error error ->
      Alcotest.failf "valid IPv6 literal rejected: %a" Siwe.pp_error error);
  (match
     Siwe.make ~domain:"[2001:db8::192.0.2.128]" ~address ~uri ~chain_id ~nonce
       ~issued_at ()
   with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "IPv4-mapped IPv6 literal rejected: %a" Siwe.pp_error error);
  check Siwe.Invalid_uri ~domain ~address ~uri:"not a uri" ~chain_id ~nonce
    ~issued_at;
  check Siwe.Invalid_nonce ~domain ~address ~uri ~chain_id ~nonce:"short"
    ~issued_at;
  check (Siwe.Invalid_timestamp "Issued At") ~domain ~address ~uri ~chain_id
    ~nonce ~issued_at:"02/01/2026";
  (match
     Siwe.make ~domain ~address ~uri ~chain_id ~nonce ~issued_at
       ~statement:"two\nlines" ()
   with
  | Error Siwe.Invalid_statement -> ()
  | _ -> Alcotest.fail "statement with a newline was accepted");
  match
    Siwe.make ~domain ~address ~uri ~chain_id ~nonce ~issued_at
      ~resources:
        (List.init 33 (fun index ->
             "https://example.com/" ^ string_of_int index))
      ()
  with
  | Error Siwe.Too_many_resources -> ()
  | _ -> Alcotest.fail "too many resources were accepted"

let test_nonce () =
  Alcotest.(check bool) "valid" true (Siwe.valid_nonce "abcdefgh");
  Alcotest.(check bool) "too short" false (Siwe.valid_nonce "abcdefg");
  Alcotest.(check bool) "punctuation" false (Siwe.valid_nonce "abcdefg-");
  Alcotest.(check bool)
    "length limit" false
    (Siwe.valid_nonce ~max_length:4 "abcdefgh")

let tests =
  [
    Alcotest.test_case "reference message" `Quick test_reference;
    Alcotest.test_case "scheme" `Quick test_scheme;
    Alcotest.test_case "options" `Quick test_options;
    Alcotest.test_case "verify" `Quick test_verify;
    Alcotest.test_case "parse errors" `Quick test_errors;
    Alcotest.test_case "make errors" `Quick test_make_errors;
    Alcotest.test_case "nonce" `Quick test_nonce;
  ]
