let u256 text =
  match U256.of_string text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid U256 %s" text

let address text =
  match Address.of_string text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok value -> value
  | Error _ -> Alcotest.failf "invalid hash %s" text

type person = { person_name : string; wallet : Address.t }

let person_ty =
  Abi.record "Person"
    (Abi.Cons
       ( Abi.field "name" Abi.string (fun value -> value.person_name),
         Abi.Cons
           (Abi.field "wallet" Abi.address (fun value -> value.wallet), Abi.Nil)
       ))
    (fun person_name wallet -> { person_name; wallet })

type mail = { from_ : person; to_ : person; contents : string }

let mail_ty =
  Abi.record "Mail"
    (Abi.Cons
       ( Abi.field "from" person_ty (fun value -> value.from_),
         Abi.Cons
           ( Abi.field "to" person_ty (fun value -> value.to_),
             Abi.Cons
               ( Abi.field "contents" Abi.string (fun value -> value.contents),
                 Abi.Nil ) ) ))
    (fun from_ to_ contents -> { from_; to_; contents })

let mail_domain =
  {
    Typed_data.name = Some "Ether Mail";
    version = Some "1";
    chain_id = Some U256.one;
    verifying_contract =
      Some (address "0xCcCCccccCCCCcCCCCCCcCcCccCcCCCcCcccccccC");
    salt = None;
  }

let cow =
  {
    person_name = "Cow";
    wallet = address "0xCD2a3d9F938E13CD947Ec05AbC7FE734Df8DD826";
  }

let bob =
  {
    person_name = "Bob";
    wallet = address "0xbBbBBBBbbBBBbbbBbbBbbbbBBbBbbbbBbBbbBBbB";
  }

let mail_value = { from_ = cow; to_ = bob; contents = "Hello, Bob!" }

let mail_types =
  {|"types": {
    "EIP712Domain": [
      {"name":"name","type":"string"},
      {"name":"version","type":"string"},
      {"name":"chainId","type":"uint256"},
      {"name":"verifyingContract","type":"address"}
    ],
    "Person": [
      {"name":"name","type":"string"},
      {"name":"wallet","type":"address"}
    ],
    "Mail": [
      {"name":"from","type":"Person"},
      {"name":"to","type":"Person"},
      {"name":"contents","type":"string"}
    ]
  }|}

let mail_json =
  {|{
    |} ^ mail_types
  ^ {|,
    "primaryType": "Mail",
    "domain": {
      "name": "Ether Mail",
      "version": "1",
      "chainId": 1,
      "verifyingContract": "0xCcCCccccCCCCcCCCCCCcCcCccCcCCCcCcccccccC"
    },
    "message": {
      "from": {"name": "Cow", "wallet": "0xCD2a3d9F938E13CD947Ec05AbC7FE734Df8DD826"},
      "to": {"name": "Bob", "wallet": "0xbBbBBBBbbBBBbbbBbbBbbbbBBbBbbbbBbBbbBBbB"},
      "contents": "Hello, Bob!"
    }
  }|}

let mail_domain_separator =
  "0xf2cee375fa42b42143804025fc449deafd50cc031ca257e0b194a650a912090f"

let mail_struct_hash =
  "0xc52c0ee5d84264471806290a3f2c4cecfc5490626bf912d01f240d7a274b371e"

let mail_digest =
  "0xbe609aee343fb3c4b28e1df9e632fca64fcfaede20f02e86244efddf30957bd2"

let check_hash message expected actual =
  Alcotest.(check string) message expected (Hash.to_hex actual)

let test_mail_typed () =
  match Typed_data.of_abi mail_ty with
  | Error error -> Alcotest.failf "of_abi failed: %a" Typed_data.pp_error error
  | Ok descriptor ->
      check_hash "domain separator" mail_domain_separator
        (Typed_data.domain_separator mail_domain);
      check_hash "struct hash" mail_struct_hash
        (Typed_data.hash_struct descriptor mail_value |> Result.get_ok);
      check_hash "digest" mail_digest
        (Typed_data.hash mail_domain descriptor mail_value |> Result.get_ok)

let test_mail_dynamic () =
  match Typed_data.of_string mail_json with
  | Error error ->
      Alcotest.failf "mail JSON failed: %a" Typed_data.pp_error error
  | Ok dynamic ->
      check_hash "domain separator" mail_domain_separator
        (Typed_data.domain_separator_dynamic dynamic);
      check_hash "message hash" mail_struct_hash
        (Typed_data.message_hash_dynamic dynamic);
      check_hash "digest" mail_digest (Typed_data.hash_dynamic dynamic);
      let again = Typed_data.of_string mail_json |> Result.get_ok in
      Alcotest.(check bool)
        "equal_dynamic" true
        (Typed_data.equal_dynamic dynamic again);
      Alcotest.(check bool)
        "pp_dynamic" true
        (String.length (Format.asprintf "%a" Typed_data.pp_dynamic dynamic) > 0)

let complex_json =
  {|{
    "types": {
      "EIP712Domain": [
        {"name":"name","type":"string"},
        {"name":"version","type":"string"},
        {"name":"chainId","type":"uint256"},
        {"name":"verifyingContract","type":"address"},
        {"name":"salt","type":"bytes32"}
      ],
      "Item": [
        {"name":"name","type":"string"},
        {"name":"data","type":"bytes"},
        {"name":"ok","type":"bool"}
      ],
      "Order": [
        {"name":"maker","type":"address"},
        {"name":"amounts","type":"uint256[]"},
        {"name":"items","type":"Item[]"},
        {"name":"salt","type":"bytes32"},
        {"name":"delta","type":"int256"},
        {"name":"tag","type":"bytes8"},
        {"name":"matrix","type":"uint16[2][]"}
      ]
    },
    "primaryType": "Order",
    "domain": {
      "name": "Lantern",
      "version": "2",
      "chainId": 11155111,
      "verifyingContract": "0x000000000000000000000000000000000000beef",
      "salt": "0x1111111111111111111111111111111111111111111111111111111111111111"
    },
    "message": {
      "maker": "0x000000000000000000000000000000000000cafe",
      "amounts": ["1", "2", "340282366920938463463374607431768211456"],
      "items": [
        {"name": "first", "data": "0xdeadbeef", "ok": true},
        {"name": "second", "data": "0x", "ok": false}
      ],
      "salt": "0x2222222222222222222222222222222222222222222222222222222222222222",
      "delta": "-123",
      "tag": "0x0102030405060708",
      "matrix": [["1", "2"], ["65535", "0"]]
    }
  }|}

let test_complex_dynamic () =
  match Typed_data.of_string complex_json with
  | Error error ->
      Alcotest.failf "complex JSON failed: %a" Typed_data.pp_error error
  | Ok dynamic ->
      check_hash "complex domain"
        "0x795092bf973b6dd18568564734bb65c3399da4f736b4c400b4f83c337c3a8451"
        (Typed_data.domain_separator_dynamic dynamic);
      check_hash "complex message"
        "0x0452df1592e5aa3e2f4cfeac0ad27c103ac10441079775a6cc229ca7e2e03dc5"
        (Typed_data.message_hash_dynamic dynamic);
      check_hash "complex digest"
        "0xd0caa227a09b4712508636ee67a3e574f568bef1234d7952914104aa69cfa507"
        (Typed_data.hash_dynamic dynamic)

let test_errors () =
  let parse text = Typed_data.of_string text in
  (match parse {|{"types":{},"primaryType":"A","domain":{},"message":{}}|} with
  | Error (Typed_data.Unknown_type _) -> ()
  | _ -> Alcotest.fail "unknown primary type was accepted");
  let missing_field =
    String.concat ""
      [
        "{\"types\":{";
        "\"EIP712Domain\":[{\"name\":\"name\",\"type\":\"string\"}],";
        "\"Mail\":[{\"name\":\"from\",\"type\":\"string\"},";
        "{\"name\":\"contents\",\"type\":\"string\"}]},";
        "\"primaryType\":\"Mail\",";
        "\"domain\":{\"name\":\"x\"},";
        "\"message\":{\"from\":\"a\"}";
        "}";
      ]
  in
  (match parse missing_field with
  | Error (Typed_data.Missing_field _) -> ()
  | _ -> Alcotest.fail "missing field was accepted");
  let cyclic =
    {|{"types":{
        "EIP712Domain":[],
        "A":[{"name":"b","type":"B"}],
        "B":[{"name":"a","type":"A"}]},
      "primaryType":"A","domain":{},"message":{"b":{"a":{}}}}|}
  in
  (match parse cyclic with
  | Error (Typed_data.Cyclic_type _) -> ()
  | _ -> Alcotest.fail "cyclic type was accepted");
  let bad_width =
    {|{"types":{
        "EIP712Domain":[],
        "A":[{"name":"value","type":"uint7"}]},
      "primaryType":"A","domain":{},"message":{"value":"1"}}|}
  in
  (match parse bad_width with
  | Error (Typed_data.Invalid_type _) -> ()
  | _ -> Alcotest.fail "invalid integer width was accepted");
  let bad_uint =
    {|{"types":{
        "EIP712Domain":[],
        "A":[{"name":"value","type":"uint8"}]},
      "primaryType":"A","domain":{},"message":{"value":"256"}}|}
  in
  (match parse bad_uint with
  | Error (Typed_data.Invalid_value _) -> ()
  | _ -> Alcotest.fail "uint8 overflow was accepted");
  let bad_fixed_array =
    {|{"types":{
        "EIP712Domain":[],
        "A":[{"name":"value","type":"uint16[2]"}]},
      "primaryType":"A","domain":{},"message":{"value":["1"]}}|}
  in
  (match parse bad_fixed_array with
  | Error (Typed_data.Invalid_value _) -> ()
  | _ -> Alcotest.fail "wrong fixed array length was accepted");
  (match
     Typed_data.of_string
       ~limits:{ Typed_data.default_limits with max_bytes = 10 }
       mail_json
   with
  | Error Typed_data.Too_large -> ()
  | _ -> Alcotest.fail "max_bytes was not enforced");
  (match
     Typed_data.of_string
       ~limits:{ Typed_data.default_limits with max_types = 1 }
       mail_json
   with
  | Error Typed_data.Too_many_types -> ()
  | _ -> Alcotest.fail "max_types was not enforced");
  (match
     Typed_data.of_string
       ~limits:{ Typed_data.default_limits with max_fields = 1 }
       mail_json
   with
  | Error Typed_data.Too_many_fields -> ()
  | _ -> Alcotest.fail "max_fields was not enforced");
  (match
     Typed_data.of_string
       ~limits:{ Typed_data.default_limits with max_depth = 1 }
       mail_json
   with
  | Error Typed_data.Too_deep -> ()
  | _ -> Alcotest.fail "max_depth was not enforced");
  (match
     Typed_data.of_string
       ~limits:{ Typed_data.default_limits with max_depth = -1 }
       mail_json
   with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "negative limit was accepted");
  (match Typed_data.of_abi (Abi.tuple2 Abi.string Abi.string) with
  | Error Typed_data.Not_a_struct -> ()
  | _ -> Alcotest.fail "tuple descriptor was accepted");
  let bad_bits =
    Abi.record "Bad"
      (Abi.Cons (Abi.field "value" (Abi.Uint 7) (fun value -> value), Abi.Nil))
      (fun value -> value)
  in
  match Typed_data.of_abi bad_bits with
  | Error (Typed_data.Invalid_type _) -> ()
  | _ -> Alcotest.fail "invalid integer width was accepted"

let test_custom_builtin_prefix () =
  let json =
    {|{"types":{
        "EIP712Domain":[],
        "uintBox":[{"name":"value","type":"uint256"}],
        "A":[{"name":"box","type":"uintBox"}]},
      "primaryType":"A","domain":{},"message":{"box":{"value":"1"}}}|}
  in
  match Typed_data.of_string json with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "custom type with a builtin prefix failed: %a"
        Typed_data.pp_error error

let deep_struct_json levels =
  let type_entry index =
    let next =
      if index + 1 = levels then "uint256" else "S" ^ string_of_int (index + 1)
    in
    ( "S" ^ string_of_int index,
      `List [ `Assoc [ ("name", `String "next"); ("type", `String next) ] ] )
  in
  let rec message index =
    if index + 1 = levels then `Assoc [ ("next", `Int 1) ]
    else `Assoc [ ("next", message (index + 1)) ]
  in
  `Assoc
    [
      ( "types",
        `Assoc (("EIP712Domain", `List []) :: List.init levels type_entry) );
      ("primaryType", `String "S0");
      ("domain", `Assoc []);
      ("message", message 0);
    ]

let test_depth_limits () =
  let json = deep_struct_json 10 in
  let limits max_depth = { Typed_data.default_limits with max_depth } in
  (match Typed_data.of_json ~limits:(limits 2) json with
  | Error Typed_data.Too_deep -> ()
  | _ -> Alcotest.fail "of_json accepted a deep struct chain");
  (match
     Typed_data.of_string ~limits:(limits 2) (Yojson.Safe.to_string json)
   with
  | Error Typed_data.Too_deep -> ()
  | _ -> Alcotest.fail "of_string accepted a deep struct chain");
  match Typed_data.of_json json with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "deep struct chain failed at default limits: %a"
        Typed_data.pp_error error

let test_array_dimension_limit () =
  let json dims value =
    let type_ = "uint8" ^ String.concat "" (List.init dims (fun _ -> "[]")) in
    `Assoc
      [
        ( "types",
          `Assoc
            [
              ("EIP712Domain", `List []);
              ( "A",
                `List
                  [
                    `Assoc
                      [ ("name", `String "value"); ("type", `String type_) ];
                  ] );
            ] );
        ("primaryType", `String "A");
        ("domain", `Assoc []);
        ("message", `Assoc [ ("value", value) ]);
      ]
  in
  (match
     Typed_data.of_json
       ~limits:{ Typed_data.default_limits with max_depth = 2 }
       (json 3 (`List []))
   with
  | Error Typed_data.Too_deep -> ()
  | Error error ->
      Alcotest.failf "three dimensions at max_depth=2: %a" Typed_data.pp_error
        error
  | Ok _ -> Alcotest.fail "three dimensions passed max_depth=2");
  (match Typed_data.of_json (json 33 (`List [])) with
  | Error Typed_data.Too_deep -> ()
  | Error error ->
      Alcotest.failf "33 dimensions at the default limit: %a"
        Typed_data.pp_error error
  | Ok _ -> Alcotest.fail "33 dimensions passed the default max_depth");
  let rec nest count =
    if count = 0 then `String "1" else `List [ nest (count - 1) ]
  in
  match Typed_data.of_json (json 32 (nest 32)) with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "32 dimensions at the default limit: %a"
        Typed_data.pp_error error

let test_object_and_type_order () =
  let json = Yojson.Safe.from_string mail_json in
  let rec reorder = function
    | `Assoc fields ->
        `Assoc
          (List.rev_map (fun (name, value) -> (name, reorder value)) fields)
    | `List items -> `List (List.map reorder items)
    | value -> value
  in
  let json =
    match reorder json with
    | `Assoc envelope ->
        `Assoc
          (List.map
             (function
               | "message", `Assoc fields ->
                   ( "message",
                     `Assoc
                       (("subject", `String "Greetings")
                       :: (fields @ [ ("contents", `String "Second value") ]))
                   )
               | entry -> entry)
             envelope)
    | _ -> Alcotest.fail "expected a typed-data object"
  in
  let limits =
    { Typed_data.default_limits with max_types = 3; max_fields = 9 }
  in
  match Typed_data.of_json ~limits json with
  | Ok dynamic ->
      check_hash "Mail digest" mail_digest (Typed_data.hash_dynamic dynamic)
  | Error error ->
      Alcotest.failf "reordered Mail failed: %a" Typed_data.pp_error error

let test_array_dimensions () =
  let check label type_ value message_hash digest =
    let json =
      Printf.sprintf
        {|{"types":{"EIP712Domain":[{"name":"name","type":"string"},{"name":"version","type":"string"},{"name":"chainId","type":"uint256"}],"Mail":[{"name":"value","type":"%s"}]},"primaryType":"Mail","domain":{"name":"T","version":"1","chainId":1},"message":{"value":%s}}|}
        type_ value
    in
    match Typed_data.of_string json with
    | Error error ->
        Alcotest.failf "%s failed: %a" label Typed_data.pp_error error
    | Ok dynamic ->
        check_hash (label ^ " message") message_hash
          (Typed_data.message_hash_dynamic dynamic);
        check_hash (label ^ " digest") digest (Typed_data.hash_dynamic dynamic)
  in
  check "uint16[2][]" "uint16[2][]" {|[["1","2"],["3","4"],["5","6"]]|}
    "0xbe46f19db4c39f4fb60a2ce5103cdf59f49840536739225ba30e2ba21c6cf642"
    "0x2e65037bca83d172fa7595672a81ac783c1ab6abd0f78d2fd248c4191f3c0981";
  check "uint16[2][3]" "uint16[2][3]" {|[["1","2"],["3","4"],["5","6"]]|}
    "0x75dc961886ec03bd7a774a27cfe72fd77784435a7d0bf54d39b4b245a6068c72"
    "0xaa8533dcdeb599621f2a8c6075f1ebe5f541e1777ac64d86a3783c76a6ebec3b";
  check "uint16[][2]" "uint16[][2]" {|[["1","2","3"],["4","5","6"]]|}
    "0x2dbb4fa45594e87313d7e16a49b1d3f9f3d7eefcc80b962a583c4412fa60fcf0"
    "0x3ecf44b77e6c86e349e57b5ed79c77700c51d87ff3ed4a7d03c5f5ae44a60e8b"

let test_noncanonical_type_names () =
  let parse type_ value =
    Typed_data.of_string
      (Printf.sprintf
         {|{"types":{"EIP712Domain":[],"A":[{"name":"value","type":"%s"}]},"primaryType":"A","domain":{},"message":{"value":%s}}|}
         type_ value)
  in
  List.iter
    (fun (type_, value) ->
      match parse type_ value with
      | Error (Typed_data.Invalid_type _) -> ()
      | Error error ->
          Alcotest.failf "%s returned the wrong error: %a" type_
            Typed_data.pp_error error
      | Ok _ -> Alcotest.failf "%s was accepted" type_)
    [ ("uint08", {|"1"|}); ("int008", {|"1"|}); ("bytes01", {|"0x01"|}) ]

type self_record = { self : self_record }

let test_cyclic_descriptor () =
  let rec descriptor =
    Abi.Record
      {
        record_name = "Node";
        record_tuple = false;
        record_fields =
          Abi.Cons
            ( {
                Abi.field_name = "self";
                field_ty = descriptor;
                field_get = (fun value -> value.self);
              },
              Abi.Nil );
        record_make = (fun self -> { self });
      }
  in
  match Typed_data.of_abi descriptor with
  | Error (Typed_data.Cyclic_type "Node") -> ()
  | Error error ->
      Alcotest.failf "unexpected error: %a" Typed_data.pp_error error
  | Ok _ -> Alcotest.fail "a cyclic descriptor was accepted"

let test_empty_domain () =
  let domain =
    {
      Typed_data.name = None;
      version = None;
      chain_id = None;
      verifying_contract = None;
      salt = None;
    }
  in
  check_hash "empty domain"
    "0x6192106f129ce05c9075d319c1fa6ea9b3ae37cbd0c1ef92e2be7137bb07baa1"
    (Typed_data.domain_separator domain)

let tests =
  [
    Alcotest.test_case "Mail typed" `Quick test_mail_typed;
    Alcotest.test_case "Mail dynamic" `Quick test_mail_dynamic;
    Alcotest.test_case "complex dynamic" `Quick test_complex_dynamic;
    Alcotest.test_case "errors" `Quick test_errors;
    Alcotest.test_case "custom builtin prefix" `Quick test_custom_builtin_prefix;
    Alcotest.test_case "depth limits" `Quick test_depth_limits;
    Alcotest.test_case "array dimension limit" `Quick test_array_dimension_limit;
    Alcotest.test_case "object and type order" `Quick test_object_and_type_order;
    Alcotest.test_case "array dimensions" `Quick test_array_dimensions;
    Alcotest.test_case "noncanonical type names" `Quick
      test_noncanonical_type_names;
    Alcotest.test_case "cyclic descriptor" `Quick test_cyclic_descriptor;
    Alcotest.test_case "empty domain" `Quick test_empty_domain;
  ]
