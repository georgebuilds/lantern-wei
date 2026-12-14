let contains text fragment =
  let fragment_length = String.length fragment in
  if fragment_length = 0 then true
  else
    let rec loop index =
      index + fragment_length <= String.length text
      && (String.sub text index fragment_length = fragment || loop (index + 1))
    in
    loop 0

let with_temp_file name contents action =
  let path = Filename.temp_file "wei-bindgen-" name in
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel contents);
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () -> action path)

let load ?contract text =
  with_temp_file ".json" text (fun path ->
      Wei_ppx.Abi_source.load ?contract path)

let load_ok ?contract text =
  match load ?contract text with
  | Ok source -> source
  | Error error ->
      Alcotest.failf "load: %s" (Wei_ppx.Bindgen_error.message error)

let load_error ?contract text =
  match load ?contract text with
  | Ok _ -> Alcotest.fail "the ABI should have been rejected"
  | Error error -> Wei_ppx.Bindgen_error.message error

let generate source =
  match
    Wei_ppx.Generator.generate (Wei_ppx.Generator.default_options "test") source
  with
  | Ok (ml, mli) -> (mli, ml)
  | Error error ->
      Alcotest.failf "generate: %s" (Wei_ppx.Bindgen_error.message error)

let generate_error source =
  match
    Wei_ppx.Generator.generate (Wei_ppx.Generator.default_options "test") source
  with
  | Ok _ -> Alcotest.fail "generation should have been rejected"
  | Error error -> Wei_ppx.Bindgen_error.message error

let load_and_generate text = generate (load_ok text)
let load_and_generate_error text = generate_error (load_ok text)

let ping =
  {|{"type":"function","name":"ping","inputs":[],"outputs":[],"stateMutability":"view"}|}

let plain_abi = "[" ^ ping ^ "]"

let function_json name inputs outputs mutability =
  Printf.sprintf
    {|{"type":"function","name":%S,"inputs":[%s],"outputs":[%s],"stateMutability":%S}|}
    name inputs outputs mutability

let input_json name type_ = Printf.sprintf {|{"name":%S,"type":%S}|} name type_
let params values = String.concat "," values

let test_plain_array () =
  let source = load_ok plain_abi in
  let mli, _ = generate source in
  Alcotest.(check bool) "ping is present" true (contains mli "val ping")

let test_foundry_artifact () =
  let source =
    load_ok ("{\"abi\":[" ^ ping ^ "],\"bytecode\":{\"object\":\"0x\"}}")
  in
  let mli, _ = generate source in
  Alcotest.(check bool) "ping is present" true (contains mli "val ping")

let test_hardhat_artifact () =
  let source =
    load_ok
      ({|{"_format":"hh-sol-artifact-1","contractName":"Pinger","abi":[|} ^ ping
     ^ "],\"bytecode\":\"0x\"}")
  in
  (match Wei_ppx.Abi_source.contract_label source with
  | Some "Pinger" -> ()
  | _ -> Alcotest.fail "the Hardhat contract name was not retained");
  let mli, _ = generate source in
  Alcotest.(check bool) "ping is present" true (contains mli "val ping")

let solc_standard =
  {|{"contracts":{"src/A.sol":{"A":{"abi":[|} ^ ping
  ^ {|]}},"src/B.sol":{"B":{"abi":[|}
  ^ function_json "pong" "" "" "view"
  ^ {|]}}}}|}

let test_solc_standard () =
  let source = load_ok ~contract:"B" solc_standard in
  let mli, _ = generate source in
  Alcotest.(check bool) "pong is present" true (contains mli "val pong");
  Alcotest.(check bool) "ping is absent" false (contains mli "val ping")

let test_solc_contract_required () =
  let message = load_error solc_standard in
  Alcotest.(check bool)
    "the ambiguity is reported" true
    (contains message "ambiguous")

let test_solc_unknown_contract () =
  let message = load_error ~contract:"Missing" solc_standard in
  Alcotest.(check bool)
    "the missing contract is reported" true
    (contains message "no contract matches")

let test_invalid_shape () =
  let message = load_error {|{"abi":42}|} in
  Alcotest.(check bool)
    "the abi array is required" true
    (contains message "not a JSON array")

let test_unknown_shape () =
  let message = load_error {|{"foo":true}|} in
  Alcotest.(check bool)
    "the input shape is reported" true
    (contains message "neither an abi member nor a contracts member")

let test_overload_suffixes () =
  let source =
    load_ok
      ("["
      ^ function_json "safeTransferFrom"
          (params
             [
               input_json "from" "address";
               input_json "to" "address";
               input_json "tokenId" "uint256";
             ])
          "" "nonpayable"
      ^ ","
      ^ function_json "safeTransferFrom"
          (params
             [
               input_json "from" "address";
               input_json "to" "address";
               input_json "tokenId" "uint256";
               input_json "data" "bytes";
             ])
          "" "nonpayable"
      ^ "]")
  in
  let mli, _ = generate source in
  Alcotest.(check bool)
    "the short overload keeps the base name" true
    (contains mli "val safe_transfer_from :");
  Alcotest.(check bool)
    "the bytes overload gains a suffix" true
    (contains mli "val safe_transfer_from_bytes :")

let test_reserved_words () =
  let source =
    load_ok
      ("["
      ^ function_json "type"
          (params [ input_json "to" "address"; input_json "type" "uint256" ])
          "" "nonpayable"
      ^ "]")
  in
  let mli, ml = generate source in
  Alcotest.(check bool)
    "the function is renamed" true (contains mli "val type_");
  Alcotest.(check bool)
    "the parameter is renamed" true (contains ml "to_ type_")

let test_name_collision () =
  let source =
    load_ok
      ("["
      ^ function_json "fooBar" "" "" "view"
      ^ ","
      ^ function_json "foo_bar" "" "" "view"
      ^ "]")
  in
  let message = generate_error source in
  Alcotest.(check bool)
    "the collision is reported" true
    (contains message "duplicate function signature")

let test_event_index_limit () =
  let event =
    {|{"type":"event","name":"TooMany","inputs":[
      {"name":"a","type":"address","indexed":true},
      {"name":"b","type":"address","indexed":true},
      {"name":"c","type":"address","indexed":true},
      {"name":"d","type":"address","indexed":true}],
      "anonymous":false}|}
  in
  let message = load_and_generate_error ("[" ^ event ^ "]") in
  Alcotest.(check bool)
    "the indexed limit is reported" true
    (contains message "at most 3")

let test_anonymous_event () =
  let event =
    {|{"type":"event","name":"Anonymous","inputs":[
      {"name":"a","type":"address","indexed":true},
      {"name":"b","type":"address","indexed":true},
      {"name":"c","type":"address","indexed":true},
      {"name":"d","type":"address","indexed":true}],
      "anonymous":true}|}
  in
  let mli, ml = load_and_generate ("[" ^ event ^ "]") in
  Alcotest.(check bool)
    "the anonymous event is generated" true
    (contains mli "module Anonymous");
  Alcotest.(check bool)
    "the anonymous event does not filter topic zero" false
    (contains ml "filter_topics ~topic")

let test_tuple_record () =
  let function_ =
    function_json "setPair"
      {|{"name":"pair","type":"tuple","components":[
        {"name":"left","type":"uint256"},
        {"name":"right","type":"address"}]}|}
      "" "nonpayable"
  in
  let mli, ml = load_and_generate ("[" ^ function_ ^ "]") in
  Alcotest.(check bool)
    "the record is exposed" true
    (contains mli "type struct_set_pair_pair = {");
  Alcotest.(check bool)
    "the nested field is named" true
    (contains mli "  left : Wei.U256.t;");
  Alcotest.(check bool)
    "the witness is generated" true
    (contains ml "struct_set_pair_pair_witness")

let test_function_type () =
  let function_ =
    function_json "callback" (input_json "callback" "function") "" "nonpayable"
  in
  let mli, ml = load_and_generate ("[" ^ function_ ^ "]") in
  Alcotest.(check bool) "the value is a string" true (contains mli "string");
  Alcotest.(check bool)
    "the witness is bytes24" true
    (contains ml "Wei.Abi.Fixed_bytes 24")

let test_deterministic () =
  let source = load_ok plain_abi in
  let first_ml, first_mli = generate source in
  let second_ml, second_mli = generate source in
  Alcotest.(check string) "the implementation is stable" first_ml second_ml;
  Alcotest.(check string) "the interface is stable" first_mli second_mli

let test_typescript_output () =
  let source = load_ok plain_abi in
  match
    Wei_ppx.Typescript.generate
      (Wei_ppx.Typescript.default_options "erc20")
      source
  with
  | Error error ->
      Alcotest.failf "typescript: %s" (Wei_ppx.Bindgen_error.message error)
  | Ok output ->
      Alcotest.(check bool)
        "the ABI const is emitted" true
        (contains output "export const erc20Abi = [");
      Alcotest.(check bool)
        "the ABI is a const" true
        (contains output "] as const;");
      Alcotest.(check bool)
        "there is no address map by default" false
        (contains output "erc20Address")

let test_typescript_addresses () =
  let source = load_ok plain_abi in
  let address =
    match Wei.Address.of_string ("0x" ^ String.make 40 '1') with
    | Ok address -> address
    | Error error -> Alcotest.failf "address: %a" Wei.Address.pp_error error
  in
  match
    Wei_ppx.Typescript.generate
      { Wei_ppx.Typescript.name = "erc20"; addresses = [ (Z.one, address) ] }
      source
  with
  | Error error ->
      Alcotest.failf "typescript: %s" (Wei_ppx.Bindgen_error.message error)
  | Ok output ->
      Alcotest.(check bool)
        "the address map is emitted" true
        (contains output "export const erc20Address = {");
      Alcotest.(check bool)
        "the chain id is a key" true
        (contains output "  1: \"0x")

let test_typescript_bad_name () =
  let source = load_ok plain_abi in
  match
    Wei_ppx.Typescript.generate
      (Wei_ppx.Typescript.default_options "bad-name")
      source
  with
  | Ok _ -> Alcotest.fail "an invalid TypeScript identifier should be rejected"
  | Error error ->
      Alcotest.(check bool)
        "the identifier error is reported" true
        (contains
           (Wei_ppx.Bindgen_error.message error)
           "not a valid identifier")

let test_malformed_abi_identifiers () =
  let check_rejected label abi_json =
    let message = load_and_generate_error abi_json in
    Alcotest.(check bool)
      (label ^ " reports invalid Solidity identifier")
      true
      (contains message "invalid Solidity")
  in
  List.iter
    (fun bad_fn ->
      check_rejected ("function " ^ bad_fn)
        ("[" ^ function_json bad_fn "" "" "view" ^ "]"))
    [ "bad-name"; "bad name"; "123start"; "bad\nline"; "bad;name" ];
  List.iter
    (fun bad_param ->
      check_rejected ("input " ^ bad_param)
        ("["
        ^ function_json "okFn" (input_json bad_param "uint256") "" "view"
        ^ "]"))
    [ "bad-param"; "123param"; "bad}field"; "bad\nparam" ];
  check_rejected "output parameter"
    ("[" ^ function_json "okFn" "" (input_json "bad-out" "uint256") "view" ^ "]");
  check_rejected "tuple component"
    ("["
    ^ function_json "setPair"
        {|{"name":"pair","type":"tuple","components":[{"name":"bad.component","type":"uint256"}]}|}
        "" "nonpayable"
    ^ "]");
  check_rejected "event name"
    {|[{"type":"event","name":"Bad-Event","inputs":[],"anonymous":false}]|};
  check_rejected "event parameter"
    {|[{"type":"event","name":"GoodEvent","inputs":[{"name":"bad-arg","type":"uint256","indexed":false}],"anonymous":false}]|};
  check_rejected "error name"
    {|[{"type":"error","name":"Bad.Error","inputs":[]}]|};
  check_rejected "error parameter"
    {|[{"type":"error","name":"GoodError","inputs":[{"name":"123arg","type":"uint256"}]}]|};
  check_rejected "constructor parameter"
    {|[{"type":"constructor","inputs":[{"name":"bad-ctor","type":"address"}],"stateMutability":"nonpayable"}]|}

let test_valid_solidity_special_identifiers () =
  let abi =
    {|[
      {"type":"function","name":"init$v2",
       "inputs":[{"name":"$target","type":"address"},{"name":"_amount","type":"uint256"}],
       "outputs":[{"name":"$ok","type":"bool"}],
       "stateMutability":"nonpayable"},
      {"type":"function","name":"_","inputs":[],"outputs":[],"stateMutability":"view"},
      {"type":"event","name":"$Initialized",
       "inputs":[{"name":"$sender","type":"address","indexed":true}],
       "anonymous":false},
      {"type":"event","name":"_Updated",
       "inputs":[{"name":"_value","type":"uint256","indexed":false}],
       "anonymous":false},
      {"type":"error","name":"$Unauthorized",
       "inputs":[{"name":"$caller","type":"address"}]},
      {"type":"error","name":"_Paused","inputs":[]}
    ]|}
  in
  let mli, ml = load_and_generate abi in
  let expected_fn_selector =
    String.sub
      (Wei.Hash.to_bytes (Wei.Keccak.hash "init$v2(address,uint256)"))
      0 4
    |> Wei.Hex.encode
  in
  let expected_err_selector =
    String.sub
      (Wei.Hash.to_bytes (Wei.Keccak.hash "$Unauthorized(address)"))
      0 4
    |> Wei.Hex.encode
  in
  Alcotest.(check bool)
    "function name mapped safely" true
    (contains mli "val init_v2 :");
  Alcotest.(check bool)
    "lone underscore mapped safely" true
    (contains mli "val value :");
  Alcotest.(check bool)
    "original Solidity name preserved" true
    (contains ml {|~name:"init$v2"|});
  Alcotest.(check bool)
    "canonical dollar selector preserved" true
    (contains ml expected_fn_selector);
  Alcotest.(check bool)
    "dollar event topic signature preserved" true
    (contains ml {|Wei.Keccak.hash "$Initialized(address)"|});
  Alcotest.(check bool)
    "dollar error selector preserved" true
    (contains ml expected_err_selector);
  Alcotest.(check bool)
    "event module starts uppercase" true
    (contains mli "module Event_initialized : sig"
    && contains mli "module Event_updated : sig");
  Alcotest.(check bool)
    "error constructor starts uppercase" true
    (contains mli "  | Error_unauthorized of {"
    && contains mli "  | Error_paused")

let test_reserved_decode_error_and_param_shadowing () =
  let decode_error_abi =
    {|[{"type":"function","name":"decodeError","inputs":[],"outputs":[],"stateMutability":"view"}]|}
  in
  let message = load_and_generate_error decode_error_abi in
  Alcotest.(check bool)
    "decodeError collides cleanly with reserved decode_error" true
    (contains message "collides with another binding");
  let shadow_abi =
    {|[{"type":"function","name":"ping","inputs":[{"name":"weiContract","type":"uint256"}],"outputs":[],"stateMutability":"view"}]|}
  in
  let _mli, ml = load_and_generate shadow_abi in
  Alcotest.(check bool)
    "weiContract parameter does not shadow wei_contract handle" true
    (contains ml "let ping wei_contract wei_contract_2 ="
    && contains ml "Wei.Contract.address wei_contract"
    && contains ml "wei_contract_2")

let test_typescript_invalid_and_duplicate_chain_ids () =
  let source = load_ok "[]" in
  let addr =
    Wei.Address.of_string "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"
    |> Result.get_ok
  in
  List.iter
    (fun (label, addresses) ->
      match
        Wei_ppx.Typescript.generate { name = "erc20"; addresses } source
      with
      | Ok _ -> Alcotest.failf "%s should have been rejected" label
      | Error (Wei_ppx.Bindgen_error.Generate _) -> ()
      | Error error ->
          Alcotest.failf "%s unexpected error: %s" label
            (Wei_ppx.Bindgen_error.message error))
    [
      ("duplicate chain id", [ (Z.one, addr); (Z.one, addr) ]);
      ("zero chain id", [ (Z.zero, addr) ]);
      ("negative chain id", [ (Z.of_int (-1), addr) ]);
    ]

let test_module_name_and_record_witness_collision () =
  let source = load_ok "[]" in
  List.iter
    (fun bad_name ->
      match
        Wei_ppx.Generator.generate
          (Wei_ppx.Generator.default_options bad_name)
          source
      with
      | Ok _ ->
          Alcotest.failf "module name %S should have been rejected" bad_name
      | Error (Wei_ppx.Bindgen_error.Generate _) -> ()
      | Error error ->
          Alcotest.failf "unexpected error for %S: %s" bad_name
            (Wei_ppx.Bindgen_error.message error))
    [ "_leading_underscore"; "quote'name"; "123digit"; "" ];
  let collision_abi =
    {|[
      {"type":"function","name":"set","inputs":[
        {"name":"pair","type":"tuple","components":[
          {"name":"a","type":"uint256"}
        ]}
      ],"outputs":[],"stateMutability":"nonpayable"},
      {"type":"function","name":"structSetPairWitness","inputs":[],"outputs":[],"stateMutability":"view"}
    ]|}
  in
  let message = load_and_generate_error collision_abi in
  Alcotest.(check bool)
    "function colliding with record witness is rejected cleanly" true
    (contains message "collides with another binding")

let tests =
  [
    Alcotest.test_case "plain array" `Quick test_plain_array;
    Alcotest.test_case "Foundry artifact" `Quick test_foundry_artifact;
    Alcotest.test_case "Hardhat artifact" `Quick test_hardhat_artifact;
    Alcotest.test_case "solc standard JSON" `Quick test_solc_standard;
    Alcotest.test_case "solc contract required" `Quick
      test_solc_contract_required;
    Alcotest.test_case "solc unknown contract" `Quick test_solc_unknown_contract;
    Alcotest.test_case "invalid shape" `Quick test_invalid_shape;
    Alcotest.test_case "unknown shape" `Quick test_unknown_shape;
    Alcotest.test_case "overload suffixes" `Quick test_overload_suffixes;
    Alcotest.test_case "reserved words" `Quick test_reserved_words;
    Alcotest.test_case "name collision" `Quick test_name_collision;
    Alcotest.test_case "event indexed limit" `Quick test_event_index_limit;
    Alcotest.test_case "anonymous event" `Quick test_anonymous_event;
    Alcotest.test_case "tuple record" `Quick test_tuple_record;
    Alcotest.test_case "function type" `Quick test_function_type;
    Alcotest.test_case "deterministic" `Quick test_deterministic;
    Alcotest.test_case "typescript output" `Quick test_typescript_output;
    Alcotest.test_case "typescript addresses" `Quick test_typescript_addresses;
    Alcotest.test_case "typescript bad name" `Quick test_typescript_bad_name;
    Alcotest.test_case "malformed ABI identifiers" `Quick
      test_malformed_abi_identifiers;
    Alcotest.test_case "valid Solidity $ and _ identifiers" `Quick
      test_valid_solidity_special_identifiers;
    Alcotest.test_case "reserved decode_error and handle shadowing" `Quick
      test_reserved_decode_error_and_param_shadowing;
    Alcotest.test_case "typescript invalid and duplicate chain ids" `Quick
      test_typescript_invalid_and_duplicate_chain_ids;
    Alcotest.test_case "module name and record witness collision" `Quick
      test_module_name_and_record_witness_collision;
  ]

let () = Alcotest.run "wei_ppx_generator" [ ("generator", tests) ]
