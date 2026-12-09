let check_result = function
  | Ok value -> value
  | Error error -> Alcotest.failf "unexpected error: %a" Hex.pp_error error

let test_encode () =
  Alcotest.(check string) "empty" "0x" (Hex.encode "");
  Alcotest.(check string) "leading zero" "0x00ab" (Hex.encode "\x00\xab");
  Alcotest.(check string)
    "lowercase" "0xdeadbeef"
    (Hex.encode "\xde\xad\xbe\xef")

let test_decode () =
  Alcotest.(check string) "empty" "" (Hex.decode "0x" |> check_result);
  Alcotest.(check string)
    "leading zero" "\x00\xab"
    (Hex.decode "0x00ab" |> check_result);
  Alcotest.(check string)
    "mixed case" "\xde\xad\xbe\xef"
    (Hex.decode "0xDeAdBeEf" |> check_result)

let test_decode_errors () =
  let check expected text =
    match Hex.decode text with
    | Error error -> Alcotest.(check bool) text true (error = expected)
    | Ok _ -> Alcotest.failf "expected %s to fail" text
  in
  check Hex.Missing_prefix "";
  check Hex.Missing_prefix "12";
  check Hex.Odd_length "0x1";
  check (Hex.Invalid_char 2) "0xg0";
  check (Hex.Invalid_char 4) "0x00g0"

let test_quantity () =
  Alcotest.(check string) "zero" "0x0" (Hex.encode_quantity Z.zero);
  Alcotest.(check string) "one" "0x1" (Hex.encode_quantity Z.one);
  Alcotest.(check string) "255" "0xff" (Hex.encode_quantity (Z.of_int 255));
  Alcotest.(check string) "256" "0x100" (Hex.encode_quantity (Z.of_int 256));
  Alcotest.(check bool)
    "zero roundtrip" true
    (Z.equal Z.zero (Hex.decode_quantity "0x0" |> check_result));
  Alcotest.(check bool)
    "big roundtrip" true
    (Z.equal
       (Z.of_string "0x123456789abcdef0")
       (Hex.decode_quantity "0x123456789abcdef0" |> check_result))

let test_quantity_errors () =
  let check expected text =
    match Hex.decode_quantity text with
    | Error error -> Alcotest.(check bool) text true (error = expected)
    | Ok _ -> Alcotest.failf "expected %s to fail" text
  in
  check Hex.Empty_quantity "0x";
  check Hex.Leading_zero "0x00";
  check Hex.Leading_zero "0x01";
  check (Hex.Invalid_char 3) "0x1zz"

let test_encode_quantity_negative () =
  match Hex.encode_quantity (Z.of_int (-1)) with
  | exception Invalid_argument _ -> ()
  | result -> Alcotest.failf "expected Invalid_argument, got %s" result

let test_large_quantity () =
  Alcotest.(check bool)
    "single digit" true
    (Z.equal (Z.of_int 0xa) (Hex.decode_quantity "0xa" |> check_result));
  let payload = String.make 400_000 'f' in
  let started = Sys.time () in
  let value = Hex.decode_quantity ("0x" ^ payload) |> check_result in
  let elapsed = Sys.time () -. started in
  Alcotest.(check bool) "value is positive" true (Z.sign value > 0);
  Alcotest.(check bool) "large quantity parses quickly" true (elapsed < 2.0)

let data_roundtrip =
  QCheck.Test.make ~name:"hex data roundtrip" ~count:200 QCheck.string
    (fun text ->
      String.equal text (Hex.encode text |> Hex.decode |> check_result))

let quantity_roundtrip =
  QCheck.Test.make ~name:"hex quantity roundtrip" ~count:200 QCheck.int
    (fun number ->
      let number = Z.of_int (abs number) in
      Z.equal number
        (Hex.encode_quantity number |> Hex.decode_quantity |> check_result))

let qcheck name test =
  Alcotest.test_case name `Quick (fun () ->
      QCheck.Test.check_exn ~rand:(Random.State.make_self_init ()) test)

let tests =
  [
    Alcotest.test_case "encode" `Quick test_encode;
    Alcotest.test_case "decode" `Quick test_decode;
    Alcotest.test_case "decode errors" `Quick test_decode_errors;
    Alcotest.test_case "quantity" `Quick test_quantity;
    Alcotest.test_case "quantity errors" `Quick test_quantity_errors;
    Alcotest.test_case "negative quantity" `Quick test_encode_quantity_negative;
    Alcotest.test_case "large quantity" `Quick test_large_quantity;
    qcheck "data roundtrip property" data_roundtrip;
    qcheck "quantity roundtrip property" quantity_roundtrip;
  ]
