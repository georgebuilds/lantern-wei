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

let two_256 = Z.shift_left Z.one 256
let two_255 = Z.shift_left Z.one 255

let signed_wrap number =
  let remainder = Z.erem number two_256 in
  if Z.compare remainder two_255 >= 0 then Z.sub remainder two_256
  else remainder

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
  check_u256 "1" (u256 "0x01");
  check_u256 "1" (u256 "0X1");
  check_u256 "1" (u256 ("0x" ^ String.make 63 '0' ^ "1"));
  (match U256.of_string ("0x" ^ String.make 65 'f') with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "65 hexadecimal digits accepted");
  (match U256.of_string "0x" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "empty hex accepted");
  (match U256.of_string "-0x1" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "negative hex accepted");
  (match U256.of_string "-1" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "negative decimal accepted");
  let max_decimal = U256.to_string U256.max_value in
  check_u256 max_decimal (u256 max_decimal);
  (match U256.of_string (Z.to_string (Z.succ (U256.to_z U256.max_value))) with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "2^256 decimal accepted");
  (match U256.of_string (String.make 78 '9') with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "78-digit out-of-range decimal accepted");
  (match U256.of_string ("0" ^ String.make 78 '9') with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "79-character decimal accepted");
  let long = "0x" ^ String.make 1_000_000 'f' in
  let started = Sys.time () in
  (match U256.of_string long with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "long hex accepted");
  let elapsed = Sys.time () -. started in
  Alcotest.(check bool) "long hex rejected quickly" true (elapsed < 1.0);
  let long_decimal = String.make 1_000_000 '9' in
  let started = Sys.time () in
  (match U256.of_string long_decimal with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "long decimal accepted");
  let elapsed = Sys.time () -. started in
  Alcotest.(check bool) "long decimal rejected quickly" true (elapsed < 1.0)

let test_u256_arithmetic () =
  let max = U256.max_value in
  check_overflow (fun () -> U256.add max U256.one);
  check_overflow (fun () -> U256.sub U256.zero U256.one);
  check_overflow (fun () -> U256.mul max (u256 "2"));
  check_u256 "0" (U256.sub max max);
  Alcotest.(check bool) "max / 1" true (U256.equal max (U256.div max U256.one));
  check_u256 "0" (U256.rem max max);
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
  check_u256
    "115792089237316195423570985008687907853269984665640564039457584007913129639935"
    (U256.mul_div max max max ~rounding:`Down);
  check_u256
    "115792089237316195423570985008687907853269984665640564039457584007913129639935"
    (U256.mul_div max max max ~rounding:`Up);
  check_overflow (fun () -> U256.mul_div max max U256.one ~rounding:`Down);
  (match U256.div U256.one U256.zero with
  | exception Division_by_zero -> ()
  | _ -> Alcotest.fail "division by zero did not raise");
  (match U256.rem U256.one U256.zero with
  | exception Division_by_zero -> ()
  | _ -> Alcotest.fail "remainder by zero did not raise");
  check_u256 "2" (U256.div (u256 "7") (u256 "3"));
  check_u256 "1" (U256.rem (u256 "7") (u256 "3"))

let test_u256_bytes () =
  Alcotest.(check string)
    "one"
    "\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\001"
    (U256.to_be_bytes U256.one);
  (match U256.of_be_bytes (U256.to_be_bytes U256.max_value) with
  | Ok value ->
      Alcotest.(check bool)
        "max roundtrip" true
        (U256.equal value U256.max_value)
  | Error _ -> Alcotest.fail "max roundtrip failed");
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
  check_i256 "255" (i256 "0xff");
  check_i256 "1" (i256 "0x01");
  check_i256 "1" (i256 "0X1");
  check_i256 "1" (i256 ("0x" ^ String.make 63 '0' ^ "1"));
  (match I256.of_string ("0x" ^ String.make 65 'f') with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "65 hexadecimal digits accepted");
  (match I256.of_string "-0x1" with
  | Error `Invalid -> ()
  | _ -> Alcotest.fail "negative hex accepted");
  (match I256.of_z (Z.succ (I256.to_z I256.max_value)) with
  | Error `Out_of_range -> ()
  | Ok _ -> Alcotest.fail "out-of-range value accepted");
  (match I256.of_z (Z.pred (I256.to_z I256.min_value)) with
  | Error `Out_of_range -> ()
  | Ok _ -> Alcotest.fail "underflowing value accepted");
  let min_decimal = I256.to_string I256.min_value in
  let max_decimal = I256.to_string I256.max_value in
  check_i256 min_decimal (i256 min_decimal);
  check_i256 max_decimal (i256 max_decimal);
  (match I256.of_string (Z.to_string (Z.succ (I256.to_z I256.max_value))) with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "positive out-of-range decimal accepted");
  (match I256.of_string (Z.to_string (Z.pred (I256.to_z I256.min_value))) with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "negative out-of-range decimal accepted");
  (match I256.of_string (String.make 78 '9') with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "78-digit out-of-range decimal accepted");
  (match I256.of_string ("-" ^ String.make 78 '9') with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "signed 78-digit out-of-range decimal accepted");
  (match I256.of_string (String.make 79 '9') with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "79-digit decimal accepted");
  (match I256.of_string ("-" ^ String.make 79 '9') with
  | Error `Out_of_range -> ()
  | _ -> Alcotest.fail "signed 79-digit decimal accepted");
  Alcotest.(check (option int)) "to_int" (Some (-42)) (I256.to_int (i256 "-42"));
  Alcotest.(check (option int)) "to_int max" None (I256.to_int I256.max_value)

let test_i256_arithmetic () =
  check_i256_overflow (fun () -> I256.add I256.max_value I256.one);
  check_i256_overflow (fun () -> I256.sub I256.min_value I256.one);
  check_i256_overflow (fun () -> I256.neg I256.min_value);
  check_i256_overflow (fun () -> I256.mul I256.max_value (i256 "2"));
  check_i256_overflow (fun () -> I256.mul I256.min_value (i256 "2"));
  check_i256_overflow (fun () -> I256.mul I256.min_value (i256 "-1"));
  check_i256_overflow (fun () -> I256.div I256.min_value (i256 "-1"));
  (match I256.rem I256.max_value I256.zero with
  | exception Division_by_zero -> ()
  | _ -> Alcotest.fail "remainder by zero did not raise");
  Alcotest.(check bool)
    "wrapping add" true
    (I256.equal I256.min_value (I256.add_wrapping I256.max_value I256.one));
  Alcotest.(check bool)
    "wrapping sub" true
    (I256.equal I256.max_value (I256.sub_wrapping I256.min_value I256.one));
  Alcotest.(check bool)
    "wrapping mul" true
    (I256.equal I256.one (I256.mul_wrapping I256.max_value I256.max_value));
  Alcotest.(check bool)
    "wrapping mul min" true
    (I256.equal I256.zero (I256.mul_wrapping I256.min_value I256.min_value));
  check_i256 "-3" (I256.div (i256 "-7") (i256 "2"));
  check_i256 "3" (I256.div (i256 "-7") (i256 "-2"));
  check_i256 "-1" (I256.rem (i256 "-7") (i256 "2"));
  check_i256 "-1" (I256.rem (i256 "-7") (i256 "-2"));
  check_i256 "-6" (I256.mul (i256 "-2") (i256 "3"));
  check_i256
    "57896044618658097711785492504343953926634992332820282019728792003956564819967"
    (I256.div I256.max_value I256.one);
  check_i256 "0" (I256.rem I256.max_value I256.max_value)

let u256_of_z z = U256.of_z z |> Result.get_ok
let i256_of_z z = I256.of_z z |> Result.get_ok
let z_two_128 = Z.shift_left Z.one 128
let z_two_255 = Z.shift_left Z.one 255

let weighted choices =
  QCheck.Gen.oneof
    (List.concat_map
       (fun (weight, generator) -> List.init weight (fun _ -> generator))
       choices)

(* Full-width values plus the boundaries that uniform 256-bit draws almost
   never reach: zero, one, the maximum, values just below and above [2^128]
   and [2^255], and values just below the maximum. *)
let u256_generator =
  let open QCheck.Gen in
  weighted
    [
      (2, return U256.zero);
      (2, return U256.one);
      (2, return U256.max_value);
      ( 2,
        map
          (fun n -> U256.sub U256.max_value (u256_of_z (Z.of_int n)))
          (int_range 0 3) );
      (2, return (u256_of_z z_two_255));
      (2, return (u256_of_z (Z.pred z_two_255)));
      (2, return (u256_of_z (Z.succ z_two_255)));
      ( 2,
        map (fun n -> u256_of_z (Z.sub z_two_128 (Z.of_int n))) (int_range 0 3)
      );
      ( 2,
        map (fun n -> u256_of_z (Z.add z_two_128 (Z.of_int n))) (int_range 0 3)
      );
      (2, map (fun n -> u256_of_z (Z.of_int n)) (int_range 0 1000));
      ( 6,
        map
          (fun bytes -> U256.of_be_bytes bytes |> Result.get_ok)
          (string_size (return 32)) );
    ]

let i256_generator =
  let open QCheck.Gen in
  weighted
    [
      (2, return I256.zero);
      (2, return I256.one);
      (2, return I256.min_value);
      (2, return I256.max_value);
      (2, return (i256_of_z (Z.of_int (-1))));
      (2, return (i256_of_z (Z.succ (I256.to_z I256.min_value))));
      (2, return (i256_of_z (Z.pred (I256.to_z I256.max_value))));
      (2, return (i256_of_z (Z.neg z_two_128)));
      (2, map (fun n -> i256_of_z (Z.of_int (-n))) (int_range 1 1000));
      (2, map (fun n -> i256_of_z (Z.of_int n)) (int_range (-1000) 1000));
      ( 6,
        map
          (fun bytes -> I256.of_be_bytes bytes |> Result.get_ok)
          (string_size (return 32)) );
    ]

let u256_arbitrary =
  QCheck.make
    ~print:(fun value -> Format.asprintf "%a" U256.pp value)
    u256_generator

let i256_arbitrary =
  QCheck.make
    ~print:(fun value -> Format.asprintf "%a" I256.pp value)
    i256_generator

let u256_z_property =
  QCheck.Test.make ~name:"U256 agrees with Z at full width" ~count:400
    (QCheck.pair u256_arbitrary u256_arbitrary) (fun (left, right) ->
      let left_z = U256.to_z left in
      let right_z = U256.to_z right in
      let checked operation =
        match operation left right with
        | value -> Some (U256.to_z value)
        | exception U256.Overflow -> None
      in
      let expected operation =
        let value = operation left_z right_z in
        if
          Z.compare value Z.zero >= 0
          && Z.compare value (U256.to_z U256.max_value) <= 0
        then Some value
        else None
      in
      let add_wrap = U256.add_wrapping left right |> U256.to_z in
      let sub_wrap = U256.sub_wrapping left right |> U256.to_z in
      let mul_wrap = U256.mul_wrapping left right |> U256.to_z in
      Z.equal add_wrap (Z.erem (Z.add left_z right_z) two_256)
      && Z.equal sub_wrap (Z.erem (Z.sub left_z right_z) two_256)
      && Z.equal mul_wrap (Z.erem (Z.mul left_z right_z) two_256)
      && checked U256.add = expected Z.add
      && checked U256.sub = expected Z.sub
      && checked U256.mul = expected Z.mul
      && (Z.equal right_z Z.zero
         ||
         let product = Z.mul left_z right_z in
         let down = Z.div product right_z in
         let up =
           if Z.equal (Z.rem product right_z) Z.zero then down else Z.succ down
         in
         Z.equal (U256.to_z (U256.div left right)) (Z.div left_z right_z)
         && Z.equal (U256.to_z (U256.rem left right)) (Z.rem left_z right_z)
         && (if Z.compare down (U256.to_z U256.max_value) > 0 then
               match U256.mul_div left right right ~rounding:`Down with
               | _ -> false
               | exception U256.Overflow -> true
             else
               Z.equal
                 (U256.to_z (U256.mul_div left right right ~rounding:`Down))
                 down)
         &&
         if Z.compare up (U256.to_z U256.max_value) > 0 then
           match U256.mul_div left right right ~rounding:`Up with
           | _ -> false
           | exception U256.Overflow -> true
         else
           Z.equal (U256.to_z (U256.mul_div left right right ~rounding:`Up)) up
         ))

let i256_z_property =
  QCheck.Test.make ~name:"I256 agrees with Z at full width" ~count:400
    (QCheck.pair i256_arbitrary i256_arbitrary) (fun (left, right) ->
      let left_z = I256.to_z left in
      let right_z = I256.to_z right in
      let checked operation =
        match operation left right with
        | value -> Some (I256.to_z value)
        | exception I256.Overflow -> None
      in
      let expected operation =
        let value = operation left_z right_z in
        if
          Z.compare value (I256.to_z I256.min_value) >= 0
          && Z.compare value (I256.to_z I256.max_value) <= 0
        then Some value
        else None
      in
      let add_wrap = I256.add_wrapping left right |> I256.to_z in
      let sub_wrap = I256.sub_wrapping left right |> I256.to_z in
      let mul_wrap = I256.mul_wrapping left right |> I256.to_z in
      Z.equal add_wrap (signed_wrap (Z.add left_z right_z))
      && Z.equal sub_wrap (signed_wrap (Z.sub left_z right_z))
      && Z.equal mul_wrap (signed_wrap (Z.mul left_z right_z))
      && checked I256.add = expected Z.add
      && checked I256.sub = expected Z.sub
      && checked I256.mul = expected Z.mul
      && (Z.equal right_z Z.zero
         ||
         match (I256.div left right, I256.rem left right) with
         | div, rem ->
             Z.equal (I256.to_z rem) (Z.rem left_z right_z)
             && Z.equal (I256.to_z div) (Z.div left_z right_z)
         | exception I256.Overflow ->
             Z.equal left_z (I256.to_z I256.min_value)
             && Z.equal right_z (Z.of_int (-1))))

let u256_bytes_property =
  QCheck.Test.make ~name:"U256 bytes roundtrip" ~count:200
    (QCheck.make
       ~print:(fun bytes -> Hex.encode bytes)
       (QCheck.Gen.string_size (QCheck.Gen.return 32)))
    (fun bytes ->
      U256.of_be_bytes bytes
      |> Result.fold
           ~ok:(fun value -> String.equal bytes (U256.to_be_bytes value))
           ~error:(fun _ -> false))

let i256_bytes_property =
  QCheck.Test.make ~name:"I256 bytes roundtrip" ~count:200
    (QCheck.make
       ~print:(fun bytes -> Hex.encode bytes)
       (QCheck.Gen.string_size (QCheck.Gen.return 32)))
    (fun bytes ->
      I256.of_be_bytes bytes
      |> Result.fold
           ~ok:(fun value -> String.equal bytes (I256.to_be_bytes value))
           ~error:(fun _ -> false))

let qcheck name test = Qcheck_support.run name test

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
