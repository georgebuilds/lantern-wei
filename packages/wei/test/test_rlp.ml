let bytes_of_hex text =
  let text =
    if String.length text >= 2 && String.sub text 0 2 = "0x" then text
    else "0x" ^ text
  in
  match Hex.decode text with
  | Ok bytes -> bytes
  | Error error -> Alcotest.failf "invalid fixture hex: %a" Hex.pp_error error

let test_valid_fixtures () =
  List.iter
    (fun (fixture : Rlp_fixtures.valid) ->
      Alcotest.(check string)
        ("encode " ^ fixture.name) ("0x" ^ fixture.encoded)
        (Hex.encode (Rlp.encode fixture.value));
      match Rlp.decode (Rlp.encode fixture.value) with
      | Ok value ->
          Alcotest.(check bool)
            ("decode " ^ fixture.name) true
            (Rlp.equal value fixture.value)
      | Error error ->
          Alcotest.failf "decode %s failed: %a" fixture.name Rlp.pp_error error)
    Rlp_fixtures.valid

let test_invalid_fixtures () =
  List.iter
    (fun (fixture : Rlp_fixtures.invalid) ->
      let encoded = bytes_of_hex fixture.encoded in
      match Rlp.decode encoded with
      | Error _ -> ()
      | Ok _ -> Alcotest.failf "invalid fixture %s was accepted" fixture.name)
    Rlp_fixtures.invalid

let test_canonical_errors () =
  let check expected text =
    match Rlp.decode (bytes_of_hex text) with
    | Error error -> Alcotest.(check bool) text true (error = expected)
    | Ok _ -> Alcotest.failf "expected %s to fail" text
  in
  check Rlp.Truncated "";
  check Rlp.Truncated "81";
  check (Rlp.Non_canonical 0) "8100";
  check (Rlp.Non_canonical 0) "817f";
  check (Rlp.Non_canonical 0) "b800";
  check (Rlp.Non_canonical 0) "f800";
  check (Rlp.Non_canonical 0) "b81000112233445566778899aabbccddeeff";
  check (Rlp.Trailing_bytes 1) "c0c0";
  Alcotest.(check bool)
    "single byte zero" true
    (Rlp.decode "\x00" = Ok (Rlp.String "\x00"));
  Alcotest.(check bool) "empty list" true (Rlp.decode "\xc0" = Ok (Rlp.List []))

let limits ?(max_depth = 32) ?(max_size = 1024) ?(max_items = 4096) () =
  { Rlp.max_depth; max_size; max_items }

let test_limits () =
  let nested = Rlp.encode (Rlp.List [ Rlp.List [ Rlp.String "" ] ]) in
  (match Rlp.decode ~limits:(limits ~max_depth:1 ()) nested with
  | Error Rlp.Too_deep -> ()
  | _ -> Alcotest.fail "expected Too_deep");
  (match
     Rlp.decode ~limits:(limits ~max_size:3 ()) (Rlp.encode (Rlp.String "abcd"))
   with
  | Error Rlp.Too_large -> ()
  | _ -> Alcotest.fail "expected Too_large");
  (match Rlp.decode ~limits:(limits ~max_size:0 ()) "\x05" with
  | Error Rlp.Too_large -> ()
  | _ -> Alcotest.fail "expected Too_large for max_size = 0");
  (match
     Rlp.decode ~limits:(limits ~max_items:4 ())
       (Rlp.encode
          (Rlp.List
             [
               Rlp.String "a";
               Rlp.String "b";
               Rlp.String "c";
               Rlp.String "d";
               Rlp.String "e";
             ]))
   with
  | Error Rlp.Too_many_items -> ()
  | _ -> Alcotest.fail "expected Too_many_items");
  let long_list =
    Rlp.encode (Rlp.List [ Rlp.List [ Rlp.String (String.make 56 'a') ] ])
  in
  (match Rlp.decode ~limits:(limits ~max_depth:1 ()) long_list with
  | Error Rlp.Too_deep -> ()
  | _ -> Alcotest.fail "expected Too_deep for a long list");
  let long_string = Rlp.encode (Rlp.String (String.make 56 'a')) in
  (match Rlp.decode ~limits:(limits ~max_size:55 ()) long_string with
  | Error Rlp.Too_large -> ()
  | _ -> Alcotest.fail "expected Too_large for a long string");
  let short_list = Rlp.encode (Rlp.List [ Rlp.String "a"; Rlp.String "b" ]) in
  (match Rlp.decode ~limits:(limits ~max_size:1 ()) short_list with
  | Error Rlp.Too_large -> ()
  | _ -> Alcotest.fail "expected Too_large for a short list");
  (match Rlp.decode ~limits:(limits ~max_depth:(-1) ()) "\xc0" with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "expected Invalid_argument");
  match Rlp.decode ~limits:(limits ~max_items:(-1) ()) "\xc0" with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "expected Invalid_argument for max_items"

let small_string = QCheck.Gen.string_size (QCheck.Gen.int_range 0 128)

let rec generator depth =
  if depth = 0 then QCheck.Gen.map (fun text -> Rlp.String text) small_string
  else
    QCheck.Gen.oneof
      [
        QCheck.Gen.map (fun text -> Rlp.String text) small_string;
        QCheck.Gen.map
          (fun values -> Rlp.List values)
          (QCheck.Gen.list_size (QCheck.Gen.int_range 0 6)
             (generator (depth - 1)));
      ]

let arbitrary =
  QCheck.make
    ~print:(fun value -> Format.asprintf "%a" Rlp.pp value)
    (generator 3)

let roundtrip_property =
  QCheck.Test.make ~name:"RLP roundtrip" ~count:100 arbitrary (fun value ->
      match Rlp.decode (Rlp.encode value) with
      | Ok decoded ->
          if Rlp.equal value decoded then true
          else
            Alcotest.failf "roundtrip changed %a (%s)" Rlp.pp value
              (Hex.encode (Rlp.encode value))
      | Error error ->
          Alcotest.failf "decode failed (%a), encoded length %d" Rlp.pp_error
            error
            (String.length (Rlp.encode value)))

let canonical_property =
  QCheck.Test.make ~name:"RLP canonical re-encoding" ~count:100 arbitrary
    (fun value ->
      let encoded = Rlp.encode value in
      match Rlp.decode encoded with
      | Ok decoded -> String.equal encoded (Rlp.encode decoded)
      | Error error ->
          Alcotest.failf "canonical decode failed (%a), encoded length %d"
            Rlp.pp_error error (String.length encoded))

let qcheck name test = Qcheck_support.run name test

let test_default_limits () =
  Alcotest.(check int) "default max_depth" 32 Rlp.default_limits.max_depth;
  Alcotest.(check int)
    "default max_size"
    (16 * 1024 * 1024)
    Rlp.default_limits.max_size;
  Alcotest.(check int) "default max_items" 65536 Rlp.default_limits.max_items;
  (* The top-level list itself counts as one item, so a 4096-element list used
     to fail against the old 4096 default. A full EIP-2930 access list can
     reach this size without approaching the byte limit. *)
  let access_list_like =
    Rlp.List
      (List.init 4096 (fun index ->
           Rlp.List
             [
               Rlp.String (String.make 20 (Char.chr (index land 0xff)));
               Rlp.List [];
             ]))
  in
  match Rlp.decode (Rlp.encode access_list_like) with
  | Ok decoded ->
      Alcotest.(check bool)
        "4096-item list roundtrip" true
        (Rlp.equal decoded access_list_like)
  | Error error ->
      Alcotest.failf "default limits reject a 4096-item list: %a" Rlp.pp_error
        error

let tests =
  [
    Alcotest.test_case "valid fixtures" `Quick test_valid_fixtures;
    Alcotest.test_case "invalid fixtures" `Quick test_invalid_fixtures;
    Alcotest.test_case "canonical errors" `Quick test_canonical_errors;
    Alcotest.test_case "limits" `Quick test_limits;
    Alcotest.test_case "default limits" `Quick test_default_limits;
    qcheck "roundtrip property" roundtrip_property;
    qcheck "canonical property" canonical_property;
  ]
