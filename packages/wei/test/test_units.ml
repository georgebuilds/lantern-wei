let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let check_parse expected text =
  match Units.parse ~decimals:6 text with
  | Ok value -> Alcotest.(check string) text expected (U256.to_string value)
  | Error error ->
      Alcotest.failf "parse %s failed: %a" text Units.pp_error error

let test_parse () =
  check_parse "0" "0";
  check_parse "1000000" "1";
  check_parse "1500000" "1.50";
  check_parse "500000" ".5";
  check_parse "1000000" "1.";
  check_parse "1500000" "1.5000000";
  check_parse "1" "0.000001";
  check_parse "0" "0.000000000";
  check_parse "18446744073709551616000000" "18446744073709551616"

let test_parse_errors () =
  let check expected text =
    match Units.parse ~decimals:6 text with
    | Error error -> Alcotest.(check bool) text true (error = expected)
    | Ok _ -> Alcotest.failf "expected %s to fail" text
  in
  check Units.Empty "";
  check Units.Negative "-1";
  check (Units.Invalid_character 1) "1x";
  check Units.Multiple_points "1.2.3";
  check Units.Missing_digits ".";
  check Units.Too_many_decimals "1.0000001";
  check Units.Overflow
    "115792089237316195423570985008687907853269984665640564039457584007913129639936";
  check Units.Overflow (String.make 1000 '9');
  check_parse "1000000" ("0" ^ String.make 1000 '0' ^ "1")

let test_format () =
  Alcotest.(check string) "zero" "0" (Units.format ~decimals:6 (u256 "0"));
  Alcotest.(check string) "one" "1" (Units.format ~decimals:6 (u256 "1000000"));
  Alcotest.(check string)
    "one half" "1.5"
    (Units.format ~decimals:6 (u256 "1500000"));
  Alcotest.(check string)
    "small" "0.000001"
    (Units.format ~decimals:6 (u256 "1"));
  Alcotest.(check string)
    "ether" "1.5"
    (Units.format_ether (u256 "1500000000000000000"));
  Alcotest.(check string) "gwei" "2.5" (Units.format_gwei (u256 "2500000000"))

let test_ether () =
  Alcotest.(check string)
    "one ether" "1000000000000000000"
    (Units.parse_ether "1" |> Result.get_ok |> U256.to_string);
  Alcotest.(check string)
    "gwei" "1500000000"
    (Units.parse_gwei "1.5" |> Result.get_ok |> U256.to_string)

let format_roundtrip =
  QCheck.Test.make ~name:"units format roundtrip" ~count:100 QCheck.int
    (fun value ->
      let value = Int.abs (value mod 1_000_000_000) in
      let amount = U256.of_int value |> Result.get_ok in
      let text = Units.format ~decimals:9 amount in
      match Units.parse ~decimals:9 text with
      | Ok parsed -> U256.equal amount parsed
      | Error _ -> false)

let qcheck name test = Qcheck_support.run name test

let tests =
  [
    Alcotest.test_case "parse" `Quick test_parse;
    Alcotest.test_case "parse errors" `Quick test_parse_errors;
    Alcotest.test_case "format" `Quick test_format;
    Alcotest.test_case "ether and gwei" `Quick test_ether;
    qcheck "format property" format_roundtrip;
  ]
