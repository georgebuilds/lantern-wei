(* Contract ABI JSON parsing.

   The parser is deliberately tolerant of unknown fields, because solc emits
   [internalType] and tools add their own annotations, but strict about every
   field that changes the canonical signature. Inputs are bounded before
   Yojson allocates a document. *)

type mutability = Pure | View | Nonpayable | Payable

type param = {
  name : string;
  type_ : string;
  components : param list;
  indexed : bool;
}

type function_ = {
  name : string;
  inputs : param list;
  outputs : param list;
  state_mutability : mutability;
}

type event = { name : string; inputs : param list; anonymous : bool }
type custom_error = { name : string; inputs : param list }
type constructor = { inputs : param list; state_mutability : mutability }

type entry =
  | Function of function_
  | Event of event
  | Custom_error of custom_error
  | Constructor of constructor
  | Fallback of mutability
  | Receive of mutability

type contract = { entries : entry list }

type parse_error =
  | Invalid_json of string
  | Too_large
  | Too_deep
  | Too_many_entries
  | Too_many_params
  | Invalid_entry of { index : int; reason : string }
  | Invalid_parameter of { path : string; reason : string }

let pp_error ppf = function
  | Invalid_json message -> Format.fprintf ppf "invalid ABI JSON: %s" message
  | Too_large -> Format.pp_print_string ppf "ABI JSON is too large"
  | Too_deep -> Format.pp_print_string ppf "ABI JSON nesting is too deep"
  | Too_many_entries -> Format.pp_print_string ppf "ABI has too many entries"
  | Too_many_params -> Format.pp_print_string ppf "ABI has too many parameters"
  | Invalid_entry { index; reason } ->
      Format.fprintf ppf "ABI entry %d: %s" index reason
  | Invalid_parameter { path; reason } ->
      Format.fprintf ppf "ABI parameter %s: %s" path reason

type limits = {
  max_bytes : int;
  max_entries : int;
  max_params : int;
  max_array_length : int;
  max_depth : int;
}

let default_limits =
  {
    max_bytes = 1024 * 1024;
    max_entries = 4096;
    max_params = 8192;
    max_array_length = 1_000_000;
    max_depth = 32;
  }

exception Fail of parse_error

let fail error = raise (Fail error)

(* Depth is checked before Yojson runs, so a hostile document cannot exhaust
   the stack inside the JSON parser. Braces and brackets inside strings do not
   count. *)
let check_depth ~max_depth text =
  let depth = ref 0 in
  let in_string = ref false in
  let escaped = ref false in
  let failure = ref None in
  String.iter
    (fun character ->
      if !failure = None then
        if !in_string then (
          if !escaped then escaped := false
          else if character = '\\' then escaped := true
          else if character = '"' then in_string := false)
        else
          match character with
          | '"' -> in_string := true
          | '{' | '[' ->
              incr depth;
              if !depth > max_depth then failure := Some Too_deep
          | '}' | ']' -> decr depth
          | _ -> ())
    text;
  !failure

let member name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let member_string ~index field = function
  | `Assoc _ as json -> (
      match member field json with
      | None -> None
      | Some (`String value) -> Some value
      | Some _ ->
          fail
            (Invalid_entry
               {
                 index;
                 reason = Printf.sprintf "field %S is not a string" field;
               }))
  | _ -> fail (Invalid_entry { index; reason = "entry is not a JSON object" })

let required_string ~index field json =
  match member_string ~index field json with
  | Some value -> value
  | None ->
      fail
        (Invalid_entry
           { index; reason = Printf.sprintf "missing field %S" field })

let member_bool ~index field = function
  | `Assoc _ as json -> (
      match member field json with
      | None -> None
      | Some (`Bool value) -> Some value
      | Some _ ->
          fail
            (Invalid_entry
               {
                 index;
                 reason = Printf.sprintf "field %S is not a boolean" field;
               }))
  | _ -> fail (Invalid_entry { index; reason = "entry is not a JSON object" })

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let is_digit = function '0' .. '9' -> true | _ -> false
let is_decimal text = String.length text > 0 && String.for_all is_digit text

let parse_array_suffixes ~path ~max_array_length text =
  let length = String.length text in
  let rec loop position suffixes =
    if position < 0 || text.[position] <> ']' then
      (String.sub text 0 (position + 1), suffixes)
    else
      match String.rindex_from_opt text (position - 1) '[' with
      | None ->
          fail
            (Invalid_parameter
               { path; reason = "array suffix is missing a '['" })
      | Some start ->
          let inside = String.sub text (start + 1) (position - start - 1) in
          let suffix =
            if inside = "" then "[]"
            else if not (is_decimal inside) then
              fail
                (Invalid_parameter
                   {
                     path;
                     reason =
                       Printf.sprintf "fixed array length %S is not a number"
                         inside;
                   })
            else if String.length inside > 1 && inside.[0] = '0' then
              fail
                (Invalid_parameter
                   {
                     path;
                     reason =
                       Printf.sprintf "fixed array length %S has a leading zero"
                         inside;
                   })
            else if String.for_all (fun character -> character = '0') inside
            then
              fail
                (Invalid_parameter
                   { path; reason = "fixed array length is zero" })
            else
              match int_of_string_opt inside with
              | Some size when size <= max_array_length -> "[" ^ inside ^ "]"
              | _ ->
                  fail
                    (Invalid_parameter
                       {
                         path;
                         reason =
                           Printf.sprintf
                             "fixed array length %S exceeds the limit" inside;
                       })
          in
          loop (start - 1) (suffix :: suffixes)
  in
  if length = 0 then fail (Invalid_parameter { path; reason = "empty type" })
  else loop (length - 1) []

let valid_uint_bits digits =
  is_decimal digits
  && String.length digits <= 3
  &&
  let bits = int_of_string digits in
  bits >= 8 && bits <= 256 && bits mod 8 = 0

let validate_base ~path base =
  if
    base = "address" || base = "bool" || base = "string" || base = "bytes"
    || base = "function"
  then base
  else if base = "uint" then "uint256"
  else if base = "int" then "int256"
  else if starts_with "bytes" base then
    let digits = String.sub base 5 (String.length base - 5) in
    if is_decimal digits && String.length digits <= 2 then
      let size = int_of_string digits in
      if size >= 1 && size <= 32 then base
      else
        fail
          (Invalid_parameter
             {
               path;
               reason = Printf.sprintf "invalid fixed bytes type %S" base;
             })
    else
      fail
        (Invalid_parameter
           { path; reason = Printf.sprintf "invalid fixed bytes type %S" base })
  else if starts_with "uint" base then
    let digits = String.sub base 4 (String.length base - 4) in
    if valid_uint_bits digits then base
    else
      fail
        (Invalid_parameter
           { path; reason = Printf.sprintf "invalid integer type %S" base })
  else if starts_with "int" base then
    let digits = String.sub base 3 (String.length base - 3) in
    if valid_uint_bits digits then base
    else
      fail
        (Invalid_parameter
           { path; reason = Printf.sprintf "invalid integer type %S" base })
  else
    fail
      (Invalid_parameter
         { path; reason = Printf.sprintf "unknown type %S" base })

let rec canonical_of_param param =
  if starts_with "tuple" param.type_ then
    let suffix = String.sub param.type_ 5 (String.length param.type_ - 5) in
    "("
    ^ String.concat "," (List.map canonical_of_param param.components)
    ^ ")" ^ suffix
  else param.type_

let param_types params = String.concat "," (List.map canonical_of_param params)
let signature_of_params name params = name ^ "(" ^ param_types params ^ ")"

let selector_of_signature signature =
  String.sub (Hash.to_bytes (Keccak.hash signature)) 0 4

type budget = { limits : limits; mutable params : int }

let count_param budget ~path =
  budget.params <- budget.params + 1;
  if budget.params > budget.limits.max_params then fail Too_many_params;
  ignore path

let rec parse_param budget ~path ~allow_indexed json =
  count_param budget ~path;
  match json with
  | `Assoc _ ->
      let name =
        match
          match member "name" json with
          | None -> None
          | Some (`String value) -> Some value
          | Some _ ->
              fail
                (Invalid_parameter
                   { path; reason = "parameter name is not a string" })
        with
        | Some name -> name
        | None -> ""
      in
      let type_ =
        match member "type" json with
        | Some (`String value) -> value
        | Some _ ->
            fail
              (Invalid_parameter
                 { path; reason = "parameter type is not a string" })
        | None ->
            fail (Invalid_parameter { path; reason = "missing parameter type" })
      in
      let base, suffixes =
        parse_array_suffixes ~path
          ~max_array_length:budget.limits.max_array_length type_
      in
      let components =
        match member "components" json with
        | None -> []
        | Some (`List values) ->
            List.mapi
              (fun index value ->
                parse_param budget
                  ~path:(Printf.sprintf "%s.components[%d]" path index)
                  ~allow_indexed:false value)
              values
        | Some _ ->
            fail
              (Invalid_parameter { path; reason = "components is not an array" })
      in
      let base =
        if base = "tuple" then (
          if components = [] then
            fail
              (Invalid_parameter { path; reason = "tuple has no components" });
          "tuple")
        else (
          if components <> [] then
            fail
              (Invalid_parameter
                 { path; reason = "components are only valid for a tuple type" });
          validate_base ~path base)
      in
      let type_ = base ^ String.concat "" suffixes in
      let indexed =
        if not allow_indexed then false
        else
          match member "indexed" json with
          | None -> false
          | Some (`Bool value) -> value
          | Some _ ->
              fail
                (Invalid_parameter { path; reason = "indexed is not a boolean" })
      in
      { name; type_; components; indexed }
  | _ ->
      fail (Invalid_parameter { path; reason = "parameter is not an object" })

let parse_params budget ~path ~allow_indexed json =
  match json with
  | `List values ->
      List.mapi
        (fun index value ->
          parse_param budget
            ~path:(Printf.sprintf "%s[%d]" path index)
            ~allow_indexed value)
        values
  | _ ->
      fail (Invalid_parameter { path; reason = "parameters are not an array" })

let parse_mutability ~index ~default json =
  match member "stateMutability" json with
  | Some (`String "pure") -> Pure
  | Some (`String "view") -> View
  | Some (`String "nonpayable") -> Nonpayable
  | Some (`String "payable") -> Payable
  | Some (`String value) ->
      fail
        (Invalid_entry
           {
             index;
             reason = Printf.sprintf "unknown state mutability %S" value;
           })
  | Some _ ->
      fail
        (Invalid_entry { index; reason = "state mutability is not a string" })
  | None -> (
      match
        (member_bool ~index "payable" json, member_bool ~index "constant" json)
      with
      | Some true, _ -> Payable
      | _, Some true -> View
      | _ -> default)

let parse_function ~index ~budget json =
  let name = required_string ~index "name" json in
  if name = "" then
    fail (Invalid_entry { index; reason = "function name is empty" });
  let inputs =
    parse_params budget
      ~path:(Printf.sprintf "entries[%d].inputs" index)
      ~allow_indexed:false
      (match member "inputs" json with Some value -> value | None -> `List [])
  in
  let outputs =
    parse_params budget
      ~path:(Printf.sprintf "entries[%d].outputs" index)
      ~allow_indexed:false
      (match member "outputs" json with
      | Some value -> value
      | None -> `List [])
  in
  Function
    {
      name;
      inputs;
      outputs;
      state_mutability = parse_mutability ~index ~default:Nonpayable json;
    }

let parse_event ~index ~budget json =
  let name = required_string ~index "name" json in
  if name = "" then
    fail (Invalid_entry { index; reason = "event name is empty" });
  let inputs =
    parse_params budget
      ~path:(Printf.sprintf "entries[%d].inputs" index)
      ~allow_indexed:true
      (match member "inputs" json with Some value -> value | None -> `List [])
  in
  let anonymous =
    Option.value (member_bool ~index "anonymous" json) ~default:false
  in
  Event { name; inputs; anonymous }

let parse_custom_error ~index ~budget json =
  let name = required_string ~index "name" json in
  if name = "" then
    fail (Invalid_entry { index; reason = "error name is empty" });
  let inputs =
    parse_params budget
      ~path:(Printf.sprintf "entries[%d].inputs" index)
      ~allow_indexed:false
      (match member "inputs" json with Some value -> value | None -> `List [])
  in
  Custom_error { name; inputs }

let parse_constructor ~index ~budget json =
  let inputs =
    parse_params budget
      ~path:(Printf.sprintf "entries[%d].inputs" index)
      ~allow_indexed:false
      (match member "inputs" json with Some value -> value | None -> `List [])
  in
  Constructor
    {
      inputs;
      state_mutability = parse_mutability ~index ~default:Nonpayable json;
    }

let parse_entry budget ~index json =
  match json with
  | `Assoc _ -> (
      let kind = required_string ~index "type" json in
      match kind with
      | "function" -> parse_function ~index ~budget json
      | "event" -> parse_event ~index ~budget json
      | "error" -> parse_custom_error ~index ~budget json
      | "constructor" -> parse_constructor ~index ~budget json
      | "fallback" ->
          Fallback (parse_mutability ~index ~default:Nonpayable json)
      | "receive" -> Receive (parse_mutability ~index ~default:Payable json)
      | other ->
          fail
            (Invalid_entry
               { index; reason = Printf.sprintf "unknown entry type %S" other })
      )
  | _ -> fail (Invalid_entry { index; reason = "entry is not an object" })

let of_json ?(limits = default_limits) (json : Yojson.Safe.t) :
    (contract, parse_error) result =
  if
    limits.max_bytes < 0 || limits.max_entries < 0 || limits.max_params < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Abi_json.of_json: negative limit";
  match json with
  | `List entries -> (
      if List.length entries > limits.max_entries then Error Too_many_entries
      else
        let budget = { limits; params = 0 } in
        try
          let parsed =
            List.mapi
              (fun index value -> parse_entry budget ~index value)
              entries
          in
          Ok { entries = parsed }
        with Fail error -> Error error)
  | _ -> Error (Invalid_json "the top-level value is not an array")

let of_string ?(limits = default_limits) text : (contract, parse_error) result =
  if
    limits.max_bytes < 0 || limits.max_entries < 0 || limits.max_params < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Abi_json.of_string: negative limit";
  if String.length text > limits.max_bytes then Error Too_large
  else
    match check_depth ~max_depth:limits.max_depth text with
    | Some error -> Error error
    | None -> (
        match Yojson.Safe.from_string text with
        | json -> of_json ~limits json
        | exception Yojson.Json_error message -> Error (Invalid_json message)
        | exception Yojson.End_of_input ->
            Error (Invalid_json "unexpected end of input")
        | exception Stack_overflow -> Error Too_deep)

let state_mutability = function
  | Pure -> "pure"
  | View -> "view"
  | Nonpayable -> "nonpayable"
  | Payable -> "payable"

let signature (function_ : function_) =
  signature_of_params function_.name function_.inputs

let selector function_ = selector_of_signature (signature function_)
let selector_hex function_ = Hex.encode (selector function_)

let event_signature (event : event) =
  signature_of_params event.name event.inputs

let event_topic event = Keccak.hash (event_signature event)

let error_signature (error : custom_error) =
  signature_of_params error.name error.inputs

let error_selector error = selector_of_signature (error_signature error)

let find_functions (contract : contract) name =
  List.filter_map
    (function
      | Function function_ when function_.name = name -> Some function_
      | _ -> None)
    contract.entries

let find_events (contract : contract) name =
  List.filter_map
    (function Event event when event.name = name -> Some event | _ -> None)
    contract.entries

let find_errors (contract : contract) name =
  List.filter_map
    (function
      | Custom_error error when error.name = name -> Some error | _ -> None)
    contract.entries

let constructors (contract : contract) =
  List.filter_map
    (function Constructor constructor -> Some constructor | _ -> None)
    contract.entries
