let read_fixture name =
  let path = Filename.concat "fixtures/abi" name in
  In_channel.with_open_bin path In_channel.input_all

let parse_fixture name =
  match Abi_json.of_string (read_fixture name) with
  | Ok contract -> contract
  | Error error ->
      Alcotest.failf "parsing %s failed: %a" name Abi_json.pp_error error

let parse_invalid name =
  match Abi_json.of_string (read_fixture name) with
  | Ok _ -> Alcotest.failf "%s was accepted" name
  | Error error -> error

let find_function contract name =
  match Abi_json.find_functions contract name with
  | [ function_ ] -> function_
  | [] -> Alcotest.failf "function %s is missing" name
  | _ -> Alcotest.failf "function %s is ambiguous" name

let test_erc20 () =
  let contract = parse_fixture "erc20.json" in
  Alcotest.(check int) "entry count" 5 (List.length contract.Abi_json.entries);
  let transfer = find_function contract "transfer" in
  Alcotest.(check string)
    "transfer signature" "transfer(address,uint256)"
    (Abi_json.signature transfer);
  Alcotest.(check string)
    "transfer selector" "0xa9059cbb"
    (Abi_json.selector_hex transfer);
  Alcotest.(check string)
    "state mutability" "nonpayable"
    (Abi_json.state_mutability transfer.Abi_json.state_mutability);
  let balance_of = find_function contract "balanceOf" in
  Alcotest.(check string)
    "balanceOf selector" "0x70a08231"
    (Abi_json.selector_hex balance_of);
  (match Abi_json.find_events contract "Transfer" with
  | [ event ] ->
      Alcotest.(check string)
        "Transfer topic"
        "0xddf252ad1be2c89b69c2b068fc378daa952ba7f163c4a11628f55a4df523b3ef"
        (Hash.to_hex (Abi_json.event_topic event));
      Alcotest.(check int)
        "indexed count" 2
        (List.fold_left
           (fun count (param : Abi_json.param) ->
             if param.indexed then count + 1 else count)
           0 event.Abi_json.inputs)
  | _ -> Alcotest.fail "Transfer event is missing");
  match Abi_json.find_errors contract "InsufficientBalance" with
  | [ error ] ->
      Alcotest.(check string)
        "error signature" "InsufficientBalance(uint256,uint256)"
        (Abi_json.error_signature error);
      Alcotest.(check int)
        "error selector length" 4
        (String.length (Abi_json.error_selector error))
  | _ -> Alcotest.fail "InsufficientBalance error is missing"

let contains text needle =
  let rec loop index =
    if index + String.length needle > String.length text then false
    else if String.equal (String.sub text index (String.length needle)) needle
    then true
    else loop (index + 1)
  in
  loop 0

let test_equal_and_pp () =
  let contract = parse_fixture "erc20.json" in
  let again = parse_fixture "erc20.json" in
  Alcotest.(check bool) "equal" true (Abi_json.equal_contract contract again);
  let printed = Format.asprintf "%a" Abi_json.pp_contract contract in
  Alcotest.(check bool)
    "pp contains transfer" true
    (contains printed "function transfer(address,uint256)")

let test_complex () =
  let contract = parse_fixture "complex.json" in
  Alcotest.(check int)
    "constructors" 1
    (List.length (Abi_json.constructors contract));
  let set_pair = find_function contract "setPair" in
  Alcotest.(check string)
    "tuple signature" "setPair((address,uint256[2]))"
    (Abi_json.signature set_pair);
  let batch = find_function contract "batch" in
  Alcotest.(check string)
    "canonicalized arrays" "batch(uint256[],bytes,bytes32[3])"
    (Abi_json.signature batch);
  Alcotest.(check string)
    "legacy constant becomes view" "view"
    (Abi_json.state_mutability batch.Abi_json.state_mutability);
  Alcotest.(check int)
    "overloads" 2
    (List.length (Abi_json.find_functions contract "overloaded"));
  (match Abi_json.find_events contract "Logged" with
  | [ event ] ->
      Alcotest.(check bool) "anonymous" true event.Abi_json.anonymous;
      Alcotest.(check string)
        "event signature" "Logged(string,int256)"
        (Abi_json.event_signature event)
  | _ -> Alcotest.fail "Logged event is missing");
  let fallback_and_receive =
    List.filter_map
      (function
        | Abi_json.Fallback mutability -> Some (`Fallback mutability)
        | Abi_json.Receive mutability -> Some (`Receive mutability)
        | _ -> None)
      contract.Abi_json.entries
  in
  Alcotest.(check int)
    "fallback and receive" 2
    (List.length fallback_and_receive)

let test_canonicalization () =
  let json =
    {|[
      {"type":"function","name":"f","stateMutability":"view",
       "inputs":[{"name":"a","type":"uint"},{"name":"b","type":"int[]"}],
       "outputs":[{"name":"c","type":"tuple[2]","components":[
         {"name":"x","type":"uint8"},{"name":"y","type":"bool"}]}]}
    ]|}
  in
  match Abi_json.of_string json with
  | Error error ->
      Alcotest.failf "canonicalization failed: %a" Abi_json.pp_error error
  | Ok contract -> (
      let function_ = find_function contract "f" in
      Alcotest.(check string)
        "signature" "f(uint256,int256[])"
        (Abi_json.signature function_);
      match function_.Abi_json.outputs with
      | [ output ] ->
          Alcotest.(check string)
            "tuple array" "(uint8,bool)[2]"
            (Abi_json.canonical_of_param output)
      | _ -> Alcotest.fail "output is missing")

let test_invalid_fixtures () =
  let check name predicate =
    match parse_invalid name with
    | error -> Alcotest.(check bool) name true (predicate error)
  in
  check "invalid_type.json" (function
    | Abi_json.Invalid_parameter { path; _ } -> String.length path > 0
    | _ -> false);
  check "tuple_without_components.json" (function
    | Abi_json.Invalid_parameter { reason; _ } -> String.length reason > 0
    | _ -> false);
  check "components_on_scalar.json" (function
    | Abi_json.Invalid_parameter { reason; _ } -> String.length reason > 0
    | _ -> false)

let test_limits () =
  (match
     Abi_json.of_string
       ~limits:{ Abi_json.default_limits with max_bytes = 1 }
       "[]"
   with
  | Error Abi_json.Too_large -> ()
  | _ -> Alcotest.fail "max_bytes was not enforced");
  let deep = String.make 64 '[' ^ String.make 64 ']' in
  (match
     Abi_json.of_string
       ~limits:{ Abi_json.default_limits with max_depth = 4 }
       deep
   with
  | Error Abi_json.Too_deep -> ()
  | Error error ->
      Alcotest.failf "max_depth returned the wrong error: %a" Abi_json.pp_error
        error
  | Ok _ -> Alcotest.fail "max_depth was not enforced");
  let one_entry =
    {|[{"type":"function","name":"f","inputs":[],"outputs":[]}]|}
  in
  (match
     Abi_json.of_string
       ~limits:{ Abi_json.default_limits with max_entries = 0 }
       one_entry
   with
  | Error Abi_json.Too_many_entries -> ()
  | _ -> Alcotest.fail "max_entries was not enforced");
  let two_params =
    {|[{"type":"function","name":"f",
        "inputs":[{"name":"a","type":"bool"},{"name":"b","type":"bool"}],
        "outputs":[]}]|}
  in
  (match
     Abi_json.of_string
       ~limits:{ Abi_json.default_limits with max_params = 1 }
       two_params
   with
  | Error Abi_json.Too_many_params -> ()
  | _ -> Alcotest.fail "max_params was not enforced");
  (match
     Abi_json.of_string
       ~limits:{ Abi_json.default_limits with max_array_length = 1000 }
       {|[{"type":"function","name":"f",
           "inputs":[{"name":"v","type":"uint256[2000000]"}],
           "outputs":[]}]|}
   with
  | Error (Abi_json.Invalid_parameter _) -> ()
  | _ -> Alcotest.fail "fixed array limit was not enforced");
  (match
     Abi_json.of_string
       ~limits:{ Abi_json.default_limits with max_depth = 4 }
       {|[{"type":"function","name":"f[[[[[[","inputs":[],"outputs":[]}]|}
   with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "brackets inside a string counted as nesting: %a"
        Abi_json.pp_error error);
  (match Abi_json.of_string "{" with
  | Error (Abi_json.Invalid_json _) -> ()
  | _ -> Alcotest.fail "invalid JSON was accepted");
  (match Abi_json.of_string "{}" with
  | Error (Abi_json.Invalid_json _) -> ()
  | _ -> Alcotest.fail "non-array ABI was accepted");
  match
    Abi_json.of_string
      ~limits:{ Abi_json.default_limits with max_depth = -1 }
      "[]"
  with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "negative limit was accepted"

let test_of_json () =
  let json =
    Yojson.Safe.from_string
      {|[{"type":"function","name":"f","stateMutability":"pure","inputs":[],"outputs":[]}]|}
  in
  match Abi_json.of_json json with
  | Ok contract ->
      Alcotest.(check int) "entries" 1 (List.length contract.Abi_json.entries)
  | Error error -> Alcotest.failf "of_json failed: %a" Abi_json.pp_error error

let test_noncanonical_widths () =
  List.iter
    (fun type_ ->
      let json =
        Printf.sprintf
          {|[{"type":"function","name":"f","stateMutability":"view","inputs":[{"name":"v","type":"%s"}],"outputs":[]}]|}
          type_
      in
      match Abi_json.of_string json with
      | Error (Abi_json.Invalid_parameter _) -> ()
      | Error error ->
          Alcotest.failf "%s returned the wrong error: %a" type_
            Abi_json.pp_error error
      | Ok _ -> Alcotest.failf "%s was accepted" type_)
    [ "uint08"; "int008"; "bytes01" ]

let tests =
  [
    Alcotest.test_case "ERC-20" `Quick test_erc20;
    Alcotest.test_case "equal and pp" `Quick test_equal_and_pp;
    Alcotest.test_case "complex contract" `Quick test_complex;
    Alcotest.test_case "canonicalization" `Quick test_canonicalization;
    Alcotest.test_case "invalid fixtures" `Quick test_invalid_fixtures;
    Alcotest.test_case "limits" `Quick test_limits;
    Alcotest.test_case "noncanonical widths" `Quick test_noncanonical_widths;
    Alcotest.test_case "of_json" `Quick test_of_json;
  ]
