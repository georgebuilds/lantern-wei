let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let encode_outcomes outcomes =
  match Abi.encode (Abi.Array (Abi.tuple2 Abi.bool Abi.bytes)) outcomes with
  | Ok bytes -> bytes
  | Error error -> Alcotest.failf "encode outcomes: %a" Abi.pp_error error

let decode_aggregate3 calldata =
  let arguments = String.sub calldata 4 (String.length calldata - 4) in
  match
    Abi.decode (Abi.Array (Abi.tuple3 Abi.address Abi.bool Abi.bytes)) arguments
  with
  | Ok calls -> calls
  | Error error -> Alcotest.failf "decode aggregate3: %a" Abi.pp_error error

let decode_aggregate3_value calldata =
  let arguments = String.sub calldata 4 (String.length calldata - 4) in
  match
    Abi.decode
      (Abi.Array (Abi.tuple4 Abi.address Abi.bool Abi.uint256 Abi.bytes))
      arguments
  with
  | Ok calls -> calls
  | Error error ->
      Alcotest.failf "decode aggregate3Value: %a" Abi.pp_error error

let test_selectors () =
  Alcotest.(check string)
    "aggregate3" "0x82ad56cb" Multicall.aggregate3_selector_hex;
  Alcotest.(check string)
    "aggregate3Value" "0x174dea71" Multicall.aggregate3_value_selector_hex

let test_aggregate3_encoding () =
  let usdc = address "0x4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a4a" in
  let owner = address "0x4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b4b" in
  let open Multicall in
  let tree =
    let+ balance =
      call ~target:usdc ~name:"balanceOf" ~returns:Abi.uint256
        Abi.[ address ]
        (fun encode -> encode owner)
    and+ supply =
      call ~target:usdc ~name:"totalSupply" ~returns:Abi.uint256 Abi.[] Fun.id
    in
    (balance, supply)
  in
  match calldata tree with
  | Error error -> Alcotest.failf "calldata: %a" pp_error error
  | Ok calldata -> (
      Alcotest.(check string)
        "selector" "0x82ad56cb"
        (Hex.encode (String.sub calldata 0 4));
      let decoded = decode_aggregate3 calldata in
      Alcotest.(check int) "call count" 2 (List.length decoded);
      let first = List.hd decoded in
      let second = List.nth decoded 1 in
      let target, allow_failure, first_data = first in
      Alcotest.(check bool) "target" true (Address.equal target usdc);
      Alcotest.(check bool) "allow failure" true allow_failure;
      Alcotest.(check int) "balance calldata" 36 (String.length first_data);
      let _, _, second_data = second in
      Alcotest.(check int) "supply calldata" 4 (String.length second_data);
      match calls tree with
      | Ok infos -> Alcotest.(check int) "call infos" 2 (List.length infos)
      | Error error -> Alcotest.failf "calls: %a" pp_error error)

let test_aggregate3_value_encoding () =
  let target = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let open Multicall in
  let tree =
    let+ first =
      call ~target ~value:(u256 "10") ~name:"deposit" ~returns:Abi.bool
        Abi.[]
        Fun.id
    and+ second = call ~target ~name:"poke" ~returns:Abi.bool Abi.[] Fun.id in
    (first, second)
  in
  match calldata tree with
  | Error error -> Alcotest.failf "calldata: %a" pp_error error
  | Ok calldata -> (
      Alcotest.(check string)
        "selector" "0x174dea71"
        (Hex.encode (String.sub calldata 0 4));
      let calls = decode_aggregate3_value calldata in
      let _, _, first_value, _ = List.hd calls in
      let _, _, second_value, _ = List.nth calls 1 in
      Alcotest.(check string) "first value" "10" (U256.to_string first_value);
      Alcotest.(check string) "second value" "0" (U256.to_string second_value);
      match total_value tree with
      | Ok total -> Alcotest.(check string) "total" "10" (U256.to_string total)
      | Error error -> Alcotest.failf "total value: %a" pp_error error)

let test_applicative_decode () =
  let target = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let open Multicall in
  let tree =
    let+ balance =
      call ~target ~name:"balanceOf" ~returns:Abi.uint256
        Abi.[ address ]
        (fun encode -> encode target)
    and+ supply =
      call ~target ~name:"totalSupply" ~returns:Abi.uint256 Abi.[] Fun.id
    in
    (balance, supply)
  in
  let return_data =
    encode_outcomes
      [
        (true, Abi.encode Abi.uint256 (u256 "42") |> Result.get_ok);
        (true, Abi.encode Abi.uint256 (u256 "100") |> Result.get_ok);
      ]
  in
  match decode tree return_data with
  | Error error -> Alcotest.failf "decode: %a" pp_error error
  | Ok (balance, supply) ->
      Alcotest.(check string) "balance" "42" (U256.to_string balance);
      Alcotest.(check string) "supply" "100" (U256.to_string supply)

let test_failed_call () =
  let target = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let open Multicall in
  let tree =
    call ~target ~name:"balanceOf" ~returns:Abi.uint256
      Abi.[ address ]
      (fun encode -> encode target)
  in
  let revert_data = Abi.encode_reason "nope" in
  let return_data = encode_outcomes [ (false, revert_data) ] in
  (match decode tree return_data with
  | Error (Call_failed failure) -> (
      Alcotest.(check int) "index" 0 failure.index;
      match failure.revert with
      | Error.Reason "nope" -> ()
      | _ -> Alcotest.fail "the revert reason should decode")
  | Error error -> Alcotest.failf "unexpected error: %a" pp_error error
  | Ok _ -> Alcotest.fail "a failed call should fail");
  match outcomes tree return_data with
  | Ok [ (false, data) ] ->
      Alcotest.(check string)
        "raw data" (Hex.encode revert_data) (Hex.encode data)
  | Ok _ -> Alcotest.fail "expected one failed outcome"
  | Error error -> Alcotest.failf "outcomes: %a" pp_error error

let test_wrong_result_count () =
  let target = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let open Multicall in
  let tree =
    call ~target ~name:"totalSupply" ~returns:Abi.uint256 Abi.[] Fun.id
  in
  let return_data = encode_outcomes [] in
  match outcomes tree return_data with
  | Error (Wrong_result_count { expected = 1; actual = 0 }) -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" pp_error error
  | Ok _ -> Alcotest.fail "a wrong result count should fail"

let test_value_overflow () =
  let target = address "0x4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c4c" in
  let open Multicall in
  let tree =
    let+ first =
      call ~target ~value:U256.max_value ~name:"a" ~returns:Abi.bool
        Abi.[]
        Fun.id
    and+ second =
      call ~target ~value:U256.max_value ~name:"b" ~returns:Abi.bool
        Abi.[]
        Fun.id
    in
    (first, second)
  in
  match total_value tree with
  | Error Value_overflow -> ()
  | Error error -> Alcotest.failf "unexpected error: %a" pp_error error
  | Ok _ -> Alcotest.fail "the sum should overflow"

let tests =
  [
    Alcotest.test_case "selectors" `Quick test_selectors;
    Alcotest.test_case "aggregate3 encoding" `Quick test_aggregate3_encoding;
    Alcotest.test_case "aggregate3Value encoding" `Quick
      test_aggregate3_value_encoding;
    Alcotest.test_case "applicative decode" `Quick test_applicative_decode;
    Alcotest.test_case "failed call" `Quick test_failed_call;
    Alcotest.test_case "wrong result count" `Quick test_wrong_result_count;
    Alcotest.test_case "value overflow" `Quick test_value_overflow;
  ]
