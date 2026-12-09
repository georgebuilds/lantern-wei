module Contract = Camavel_shared.Contract
module Contract_yojson = Camavel_http.Contract_yojson
module Contracts = Wei_camavel.Contracts

let address text =
  match Wei.Address.of_string text with
  | Ok address -> address
  | Error error ->
      Alcotest.failf "invalid address: %a" Wei.Address.pp_error error

let hash text =
  match Wei.Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Wei.Hash.pp_error error

let decode contract json =
  match Contract_yojson.decode contract json with
  | Ok value -> value
  | Error errors ->
      Alcotest.failf "decode failed: %s"
        (String.concat "; "
           (List.map
              (fun (error : Contract_yojson.decode_error) -> error.message)
              errors))

let test_address_roundtrip () =
  let value = address "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2" in
  let json = Contract_yojson.encode Contracts.address value in
  Alcotest.(check string)
    "checksummed wire value"
    (`String "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2"
   |> Yojson.Safe.to_string)
    (Yojson.Safe.to_string json);
  Alcotest.(check bool)
    "roundtrip" true
    (Wei.Address.equal value (decode Contracts.address json));
  (match
     Contract_yojson.decode Contracts.address
       (`String "0xc02aaa39b223fe8d0a0e5c4f27ead9083c756cc2")
   with
  | Ok _ -> Alcotest.fail "a lowercase address is not canonical"
  | Error _ -> ());
  match Contract_yojson.decode Contracts.address (`Int 7) with
  | Ok _ -> Alcotest.fail "an address is not a JSON number"
  | Error _ -> ()

let test_hash_roundtrip () =
  let value =
    hash "0x490d2a83c739dc9b701942eff5a29d8dff2fc7ae065f471683141702708041d3"
  in
  let json = Contract_yojson.encode Contracts.hash value in
  Alcotest.(check bool)
    "wire is the lowercase hex string" true
    (match json with
    | `String text ->
        String.equal text
          "0x490d2a83c739dc9b701942eff5a29d8dff2fc7ae065f471683141702708041d3"
    | _ -> false);
  Alcotest.(check bool)
    "roundtrip" true
    (Wei.Hash.equal value (decode Contracts.hash json));
  match Contract_yojson.decode Contracts.hash (`String "0x1234") with
  | Ok _ -> Alcotest.fail "a short hash is rejected"
  | Error _ -> ()

let test_uint256_travels_as_a_decimal_string () =
  let value = Wei.U256.max_value in
  let json = Contract_yojson.encode Contracts.uint256 value in
  Alcotest.(check bool)
    "wire is a JSON string, not a number" true
    (match json with
    | `String text ->
        String.equal text
          "115792089237316195423570985008687907853269984665640564039457584007913129639935"
    | _ -> false);
  Alcotest.(check bool)
    "roundtrip" true
    (Wei.U256.equal value (decode Contracts.uint256 json));
  (match Contract_yojson.decode Contracts.uint256 (`Int 42) with
  | Ok _ -> Alcotest.fail "a JSON number is rejected to protect precision"
  | Error _ -> ());
  match Contract_yojson.decode Contracts.uint256 (`String "042") with
  | Ok _ -> Alcotest.fail "leading zeroes are not canonical"
  | Error _ -> ()

let test_fixtures_roundtrip () =
  let contracts =
    [
      Contract.Any Contracts.address;
      Contract.Any Contracts.hash;
      Contract.Any Contracts.uint256;
    ]
  in
  match
    Contract_yojson.verify_custom_fixtures ~fixtures_dir:"fixtures/contracts"
      contracts
  with
  | Ok count -> Alcotest.(check int) "three custom fixtures" 3 count
  | Error errors ->
      Alcotest.failf "fixtures failed: %s"
        (String.concat "; "
           (List.map
              (fun (error : Contract_yojson.fixture_error) ->
                Printf.sprintf "%s (%s): %s" error.contract_name error.fixture
                  error.reason)
              errors))

let () =
  Alcotest.run "wei_camavel_contracts"
    [
      ( "contracts",
        [
          Alcotest.test_case "address roundtrip" `Quick test_address_roundtrip;
          Alcotest.test_case "hash roundtrip" `Quick test_hash_roundtrip;
          Alcotest.test_case "uint256 as decimal string" `Quick
            test_uint256_travels_as_a_decimal_string;
          Alcotest.test_case "fixtures roundtrip" `Quick test_fixtures_roundtrip;
        ] );
    ]
