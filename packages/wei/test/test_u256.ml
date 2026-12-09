let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let i256 text =
  match I256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid I256 %s" text

let check_u256 expected actual =
  Alcotest.(check string) "U256" expected (U256.to_string actual)

let check_i256 expected actual =
  Alcotest.(check string) "I256" expected (I256.to_string actual)

let check_overflow thunk =
  match thunk () with
  | exception U256.Overflow -> ()
  | value ->
      Alcotest.failf "expected U256 overflow, got %s" (U256.to_string value)

let check_i256_overflow thunk =
  match thunk () with
  | exception I256.Overflow -> ()
  | value ->
      Alcotest.failf "expected I256 overflow, got %s" (I256.to_string value)

let test_u256_bounds () =
  check_u256 "0" U256.zero;
  check_u256
    "115792089237316195423570985008687907853269984665640564039457584007913129639935"
    U256.max_value;
  (match U256.of_z (Z.of_int (-1)) with
  | Error `Out_of_range -> ()
  | Ok _ -> Alcotest.fail "negative value accepted");
  (match U256.of_z (Z.succ (U256.to_z U256.max_value)) with
  | Error `Out_of_range -> ()
  | Ok _ -> Alcotest.fail "out-of-range value accepted");
  Alcotest.(check string)
    "max bytes" (String.make 32 '\xff')
    (U256.to_be_bytes U256.max_value);
  Alcotest.(check string)
    "hex max"
    ("0x" ^ String.make 64 'f')
    (U256.to_hex U256.max_value);
  (match U256.of_string "0x00" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "leading zero accepted");
  match U256.of_string "-1" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "negative decimal accepted"

let test_u256_arithmetic () =
  let max = U256.max_value in
  check_overflow (fun () -> U256.add max U256.one);
  check_overflow (fun () -> U256.sub U256.zero U256.one);
  check_overflow (fun () -> U256.mul max (u256 "2"));
  Alcotest.(check bool)
    "wrapping add" true
    (U256.equal U256.zero (U256.add_wrapping max U256.one));
  Alcotest.(check bool)
    "wrapping sub" true
    (U256.equal max (U256.sub_wrapping U256.zero U256.one));
  Alcotest.(check bool)
    "wrapping mul" true
    (U256.equal U256.one (U256.mul_wrapping max max));
  check_u256 "33"
    (U256.mul_div (u256 "10") (u256 "10") (u256 "3") ~rounding:`Down);
  check_u256 "34"
    (U256.mul_div (u256 "10") (u256 "10") (u256 "3") ~rounding:`Up);
  (match U256.div U256.one U256.zero with
  | exception Division_by_zero -> ()
  | _ -> Alcotest.fail "division by zero did not raise");
  check_u256 "2" (U256.div (u256 "7") (u256 "3"));
  check_u256 "1" (U256.rem (u256 "7") (u256 "3"))

let test_u256_bytes () =
  Alcotest.(check string)
    "one"
    "\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\001"
    (U256.to_be_bytes U256.one);
  (match U256.of_be_bytes (U256.to_be_bytes (u256 "0x123456789abcdef")) with
  | Ok value ->
      Alcotest.(check bool)
        "roundtrip" true
        (U256.equal (u256 "0x123456789abcdef") value)
  | Error _ -> Alcotest.fail "roundtrip failed");
  (match U256.of_be_bytes "short" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "short byte string accepted");
  Alcotest.(check (option int)) "to_int" (Some 42) (U256.to_int (u256 "42"));
  Alcotest.(check (option int)) "to_int max" None (U256.to_int U256.max_value)

let test_i256_bounds () =
  check_i256
    "-57896044618658097711785492504343953926634992332820282019728792003956564819968"
    I256.min_value;
  check_i256
    "57896044618658097711785492504343953926634992332820282019728792003956564819967"
    I256.max_value;
  Alcotest.(check string)
    "minus one bytes" (String.make 32 '\xff')
    (I256.to_be_bytes (i256 "-1"));
  Alcotest.(check string)
    "min bytes"
    ("\x80" ^ String.make 31 '\000')
    (I256.to_be_bytes I256.min_value);
  (match I256.of_be_bytes (I256.to_be_bytes I256.min_value) with
  | Ok value ->
      Alcotest.(check bool)
        "min roundtrip" true
        (I256.equal value I256.min_value)
  | Error _ -> Alcotest.fail "min roundtrip failed");
  check_i256 "-1"
    (i256 "0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff");
  match I256.of_z (Z.succ (I256.to_z I256.max_value)) with
  | Error `Out_of_range -> ()
  | Ok _ -> Alcotest.fail "out-of-range value accepted"

let test_i256_arithmetic () =
  check_i256_overflow (fun () -> I256.add I256.max_value I256.one);
  check_i256_overflow (fun () -> I256.sub I256.min_value I256.one);
  check_i256_overflow (fun () -> I256.neg I256.min_value);
  Alcotest.(check bool)
    "wrapping add" true
    (I256.equal I256.min_value (I256.add_wrapping I256.max_value I256.one));
  Alcotest.(check bool)
    "wrapping sub" true
    (I256.equal I256.max_value (I256.sub_wrapping I256.min_value I256.one));
  check_i256 "-3" (I256.div (i256 "-7") (i256 "2"));
  check_i256 "-1" (I256.rem (i256 "-7") (i256 "2"));
  check_i256 "-6" (I256.mul (i256 "-2") (i256 "3"))

let u256_z_property =
  QCheck.Test.make ~name:"U256 agrees with Z" ~count:200
    (QCheck.pair QCheck.nat QCheck.nat) (fun (left, right) ->
      let left = left mod 1_000_000 in
      let right = right mod 1_000_000 in
      let left_u = U256.of_int left |> Result.get_ok in
      let right_u = U256.of_int right |> Result.get_ok in
      let add = U256.add left_u right_u |> U256.to_z in
      let sub =
        match U256.sub left_u right_u with
        | value -> Some (U256.to_z value)
        | exception U256.Overflow -> None
      in
      let mul = U256.mul left_u right_u |> U256.to_z in
      let expected_sub =
        if left >= right then Some (Z.of_int (left - right)) else None
      in
      Z.equal add (Z.of_int (left + right))
      && sub = expected_sub
      && Z.equal mul (Z.of_int (left * right)))

let i256_z_property =
  QCheck.Test.make ~name:"I256 agrees with Z" ~count:200
    (QCheck.pair QCheck.int QCheck.int) (fun (left, right) ->
      let left = left mod 1_000_000 in
      let right = 1 + (((right mod 999_999) + 999_999) mod 999_999) in
      let left_i = I256.of_int left |> Result.get_ok in
      let right_i = I256.of_int right |> Result.get_ok in
      let add = I256.add left_i right_i |> I256.to_z in
      let sub = I256.sub left_i right_i |> I256.to_z in
      let mul = I256.mul left_i right_i |> I256.to_z in
      let div = I256.div left_i right_i |> I256.to_z in
      Z.equal add (Z.of_int (left + right))
      && Z.equal sub (Z.of_int (left - right))
      && Z.equal mul (Z.of_int (left * right))
      && Z.equal div (Z.div (Z.of_int left) (Z.of_int right)))

let u256_bytes_property =
  QCheck.Test.make ~name:"U256 bytes roundtrip" ~count:100
    (QCheck.make (QCheck.Gen.string_size (QCheck.Gen.return 32)))
    (fun bytes ->
      U256.of_be_bytes bytes
      |> Result.fold
           ~ok:(fun value -> String.equal bytes (U256.to_be_bytes value))
           ~error:(fun _ -> false))

let i256_bytes_property =
  QCheck.Test.make ~name:"I256 bytes roundtrip" ~count:100
    (QCheck.make (QCheck.Gen.string_size (QCheck.Gen.return 32)))
    (fun bytes ->
      I256.of_be_bytes bytes
      |> Result.fold
           ~ok:(fun value -> String.equal bytes (I256.to_be_bytes value))
           ~error:(fun _ -> false))

let qcheck name test =
  Alcotest.test_case name `Quick (fun () -> QCheck.Test.check_exn test)

let tests =
  [
    Alcotest.test_case "U256 bounds" `Quick test_u256_bounds;
    Alcotest.test_case "U256 arithmetic" `Quick test_u256_arithmetic;
    Alcotest.test_case "U256 bytes" `Quick test_u256_bytes;
    Alcotest.test_case "I256 bounds" `Quick test_i256_bounds;
    Alcotest.test_case "I256 arithmetic" `Quick test_i256_arithmetic;
    qcheck "U256/Z property" u256_z_property;
    qcheck "I256/Z property" i256_z_property;
    qcheck "U256 bytes property" u256_bytes_property;
    qcheck "I256 bytes property" i256_bytes_property;
  ]
