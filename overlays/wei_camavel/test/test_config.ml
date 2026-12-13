module Config = Wei_camavel.Config
module Source = Camavel.Config.Source
module App_env = Camavel.Config.App_env

let decode ?app_env pairs = Config.decode ?app_env (Source.of_assoc pairs)

let contains haystack needle =
  let haystack_len = String.length haystack in
  let needle_len = String.length needle in
  let rec loop index =
    if index + needle_len > haystack_len then false
    else if String.sub haystack index needle_len = needle then true
    else loop (index + 1)
  in
  needle_len = 0 || loop 0

let ok = function
  | Ok value -> value
  | Error errors ->
      Alcotest.failf "decode failed: %a" Camavel.Config.Boot_error.pp errors

let expect_error key pairs =
  match decode pairs with
  | Ok _ -> Alcotest.failf "expected %s to fail" key
  | Error errors ->
      Alcotest.(check bool)
        (Printf.sprintf "error mentions %s" key)
        true
        (List.exists
           (fun (issue : Camavel.Config.Boot_error.issue) ->
             String.equal issue.key key)
           errors)

let base =
  [
    ("WEI_RPC_URLS", "https://rpc.example.com/v1,https://backup.example.com");
    ("WEI_CHAIN_ID", "1");
    ("WEI_SIWE_DOMAIN", "app.example.com");
  ]

let test_valid () =
  let config = ok (decode base) in
  Alcotest.(check int) "two endpoints" 2 (List.length (Config.rpc_urls config));
  Alcotest.(check string) "chain id" "1" (Z.to_string (Config.chain_id config));
  Alcotest.(check (option string))
    "domain" (Some "app.example.com")
    (Config.siwe_domain config);
  Alcotest.(check bool) "no signer" true (Option.is_none (Config.signer config));
  let printed = Format.asprintf "%a" Config.pp config in
  Alcotest.(check bool)
    "printer hides endpoints" true
    (not (contains printed "rpc.example.com"));
  Alcotest.(check bool)
    "printer labels redaction" true
    (contains printed "REDACTED")

let test_missing_rpc_urls () = expect_error "WEI_RPC_URLS" []

let test_empty_rpc_url () =
  expect_error "WEI_RPC_URLS"
    [ ("WEI_RPC_URLS", "https://rpc.example.com, ,https://other.example.com") ]

let test_invalid_rpc_scheme () =
  expect_error "WEI_RPC_URLS"
    [ ("WEI_RPC_URLS", "ftp://rpc.example.com"); ("WEI_CHAIN_ID", "1") ]

let test_invalid_chain_id () =
  expect_error "WEI_CHAIN_ID"
    [ ("WEI_RPC_URLS", "https://rpc.example.com"); ("WEI_CHAIN_ID", "zero") ];
  expect_error "WEI_CHAIN_ID"
    [ ("WEI_RPC_URLS", "https://rpc.example.com"); ("WEI_CHAIN_ID", "0") ]

let test_production_requires_domain () =
  match
    decode ~app_env:App_env.Production [ List.nth base 0; List.nth base 1 ]
  with
  | Ok _ -> Alcotest.fail "production without a domain must fail"
  | Error errors ->
      Alcotest.(check bool)
        "domain issue" true
        (List.exists
           (fun (issue : Camavel.Config.Boot_error.issue) ->
             String.equal issue.key "WEI_SIWE_DOMAIN"
             && String.equal issue.code "missing_required")
           errors)

let test_domain_optional_in_development () =
  let config = ok (decode [ List.nth base 0; List.nth base 1 ]) in
  Alcotest.(check (option string)) "no domain" None (Config.siwe_domain config)

let test_invalid_domain () =
  expect_error "WEI_SIWE_DOMAIN"
    [
      ("WEI_RPC_URLS", "https://rpc.example.com");
      ("WEI_CHAIN_ID", "1");
      ("WEI_SIWE_DOMAIN", "https://app.example.com/login");
    ]

let test_signer_pair () =
  let config =
    ok
      (decode
         (base
         @ [
             ("WEI_SIGNER_KEYSTORE", "/run/secrets/keystore.json");
             ("WEI_SIGNER_PASSWORD_FILE", "/run/secrets/keystore-password");
           ]))
  in
  match Config.signer config with
  | Some signer ->
      Alcotest.(check string)
        "keystore" "/run/secrets/keystore.json" signer.Config.keystore_path;
      Alcotest.(check string)
        "password file" "/run/secrets/keystore-password" signer.password_file
  | None -> Alcotest.fail "the signer should be configured"

let test_partial_signer () =
  expect_error "WEI_SIGNER_PASSWORD_FILE"
    (base @ [ ("WEI_SIGNER_KEYSTORE", "/run/secrets/keystore.json") ]);
  expect_error "WEI_SIGNER_KEYSTORE"
    (base @ [ ("WEI_SIGNER_PASSWORD_FILE", "/run/secrets/password") ])

let test_raw_private_key_rejected () =
  match decode (base @ [ ("WEI_PRIVATE_KEY", "0xdeadbeef") ]) with
  | Ok _ -> Alcotest.fail "a raw private key must be rejected"
  | Error errors ->
      Alcotest.(check bool)
        "unsupported code" true
        (List.exists
           (fun (issue : Camavel.Config.Boot_error.issue) ->
             String.equal issue.code "raw_private_key_unsupported")
           errors)

let request_field body name =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let result body value =
  let id = match request_field body "id" with Some id -> id | None -> `Null in
  `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", value) ]
  |> Yojson.Safe.to_string

let mock_chain chain_id =
  Wei_eio.Transport.of_fun ~name:"mock" (fun body ->
      match request_field body "method" with
      | Some (`String "eth_chainId") ->
          Ok (result body (`String (Wei.Hex.encode_quantity chain_id)))
      | _ -> Error (Wei.Error.Malformed_response "unexpected method"))

let test_chain_id_mismatch_fails_startup () =
  let config = ok (decode base) in
  (match Config.provider config (mock_chain (Z.of_int 5)) with
  | Ok _ -> Alcotest.fail "a chain-id mismatch must fail startup"
  | Error _ -> ());
  match Config.provider config (mock_chain Z.one) with
  | Ok provider ->
      Alcotest.(check string)
        "provider chain" "1"
        (Z.to_string (Wei_eio.Provider.chain_id provider))
  | Error error ->
      Alcotest.failf "unexpected provider error: %a" Wei.Error.pp error

let test_rpc_url_errors_redact_credentials () =
  let check_redacted label raw_urls =
    match decode [ ("WEI_RPC_URLS", raw_urls); ("WEI_CHAIN_ID", "1") ] with
    | Ok _ -> Alcotest.failf "%s should have been rejected" label
    | Error errors ->
        let rendered =
          Format.asprintf "%a" Camavel.Config.Boot_error.pp errors
        in
        Alcotest.(check bool)
          (label ^ " reports invalid_rpc_url")
          true
          (List.exists
             (fun (issue : Camavel.Config.Boot_error.issue) ->
               String.equal issue.key "WEI_RPC_URLS"
               && String.equal issue.code "invalid_rpc_url")
             errors);
        List.iter
          (fun forbidden ->
            Alcotest.(check bool)
              (Printf.sprintf "%s hides %S in Boot_error.pp" label forbidden)
              false
              (contains rendered forbidden);
            List.iter
              (fun (issue : Camavel.Config.Boot_error.issue) ->
                Alcotest.(check bool)
                  (Printf.sprintf "%s hides %S in issue.message" label forbidden)
                  false
                  (contains issue.message forbidden))
              errors)
          [ "key@rpc"; "/key"; "qkey"; "rpc.example.com" ]
  in
  check_redacted "unsupported scheme with credentials"
    "ftp://key@rpc.example.com/key?token=qkey";
  check_redacted "missing host with path and query credentials"
    "https:///key?token=qkey";
  check_redacted "whitespace with credentials"
    "https://key@rpc.example.com/key https://backup.example.com/key"

let () =
  Alcotest.run "wei_camavel_config"
    [
      ( "config",
        [
          Alcotest.test_case "valid configuration" `Quick test_valid;
          Alcotest.test_case "missing WEI_RPC_URLS" `Quick test_missing_rpc_urls;
          Alcotest.test_case "empty endpoint" `Quick test_empty_rpc_url;
          Alcotest.test_case "unsupported scheme" `Quick test_invalid_rpc_scheme;
          Alcotest.test_case "invalid chain id" `Quick test_invalid_chain_id;
          Alcotest.test_case "production requires a domain" `Quick
            test_production_requires_domain;
          Alcotest.test_case "domain is optional in development" `Quick
            test_domain_optional_in_development;
          Alcotest.test_case "invalid domain" `Quick test_invalid_domain;
          Alcotest.test_case "keystore and password pair" `Quick
            test_signer_pair;
          Alcotest.test_case "partial signer configuration" `Quick
            test_partial_signer;
          Alcotest.test_case "raw private key rejected" `Quick
            test_raw_private_key_rejected;
          Alcotest.test_case "chain-id mismatch fails startup" `Quick
            test_chain_id_mismatch_fails_startup;
          Alcotest.test_case "RPC URL errors redact credentials" `Quick
            test_rpc_url_errors_redact_credentials;
        ] );
    ]
