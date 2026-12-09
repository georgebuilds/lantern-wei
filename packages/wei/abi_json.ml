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

let ( let* ) = Result.bind
let ( let+ ) result f = Result.map f result

let mapi_result f list =
  let rec loop index = function
    | [] -> Ok []
    | value :: rest ->
        let* value = f ~index value in
        let* rest = loop (index + 1) rest in
        Ok (value :: rest)
  in
  loop 0 list

let entry_error ~index reason = Error (Invalid_entry { index; reason })
let param_error ~path reason = Error (Invalid_parameter { path; reason })

let member name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let member_string ~index field = function
  | `Assoc _ as json -> (
      match member field json with
      | None -> Ok None
      | Some (`String value) -> Ok (Some value)
      | Some _ ->
          entry_error ~index (Printf.sprintf "field %S is not a string" field))
  | _ -> entry_error ~index "entry is not a JSON object"

let required_string ~index field json =
  let* value = member_string ~index field json in
  match value with
  | Some value -> Ok value
  | None -> entry_error ~index (Printf.sprintf "missing field %S" field)

let member_bool ~index field = function
  | `Assoc _ as json -> (
      match member field json with
      | None -> Ok None
      | Some (`Bool value) -> Ok (Some value)
      | Some _ ->
          entry_error ~index (Printf.sprintf "field %S is not a boolean" field))
  | _ -> entry_error ~index "entry is not a JSON object"

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let is_digit = function '0' .. '9' -> true | _ -> false
let is_decimal text = String.length text > 0 && String.for_all is_digit text

let parse_array_suffixes ~path ~max_array_length text =
  let length = String.length text in
  let rec loop position suffixes =
    if position < 0 || text.[position] <> ']' then
      Ok (String.sub text 0 (position + 1), suffixes)
    else
      match String.rindex_from_opt text (position - 1) '[' with
      | None -> param_error ~path "array suffix is missing a '['"
      | Some start ->
          let inside = String.sub text (start + 1) (position - start - 1) in
          let* suffix =
            if inside = "" then Ok "[]"
            else if not (is_decimal inside) then
              param_error ~path
                (Printf.sprintf "fixed array length %S is not a number" inside)
            else if String.length inside > 1 && inside.[0] = '0' then
              param_error ~path
                (Printf.sprintf "fixed array length %S has a leading zero"
                   inside)
            else if String.for_all (fun character -> character = '0') inside
            then param_error ~path "fixed array length is zero"
            else
              match int_of_string_opt inside with
              | Some size when size <= max_array_length ->
                  Ok ("[" ^ inside ^ "]")
              | _ ->
                  param_error ~path
                    (Printf.sprintf "fixed array length %S exceeds the limit"
                       inside)
          in
          loop (start - 1) (suffix :: suffixes)
  in
  if length = 0 then param_error ~path "empty type" else loop (length - 1) []

let valid_uint_bits digits =
  is_decimal digits
  && String.length digits <= 3
  && digits.[0] <> '0'
  &&
  let bits = int_of_string digits in
  bits >= 8 && bits <= 256 && bits mod 8 = 0

let validate_base ~path base =
  if
    base = "address" || base = "bool" || base = "string" || base = "bytes"
    || base = "function"
  then Ok base
  else if base = "uint" then Ok "uint256"
  else if base = "int" then Ok "int256"
  else if starts_with "bytes" base then
    let digits = String.sub base 5 (String.length base - 5) in
    if is_decimal digits && String.length digits <= 2 && digits.[0] <> '0' then
      let size = int_of_string digits in
      if size >= 1 && size <= 32 then Ok base
      else param_error ~path (Printf.sprintf "invalid fixed bytes type %S" base)
    else param_error ~path (Printf.sprintf "invalid fixed bytes type %S" base)
  else if starts_with "uint" base then
    let digits = String.sub base 4 (String.length base - 4) in
    if valid_uint_bits digits then Ok base
    else param_error ~path (Printf.sprintf "invalid integer type %S" base)
  else if starts_with "int" base then
    let digits = String.sub base 3 (String.length base - 3) in
    if valid_uint_bits digits then Ok base
    else param_error ~path (Printf.sprintf "invalid integer type %S" base)
  else param_error ~path (Printf.sprintf "unknown type %S" base)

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

let count_param budget =
  budget.params <- budget.params + 1;
  if budget.params > budget.limits.max_params then Error Too_many_params
  else Ok ()

let parse_indexed ~path ~allow_indexed json =
  if not allow_indexed then Ok false
  else
    match member "indexed" json with
    | None -> Ok false
    | Some (`Bool value) -> Ok value
    | Some _ -> param_error ~path "indexed is not a boolean"

let rec parse_param budget ~path ~allow_indexed json =
  let* () = count_param budget in
  match json with
  | `Assoc _ ->
      let* name =
        match member "name" json with
        | None -> Ok ""
        | Some (`String value) -> Ok value
        | Some _ -> param_error ~path "parameter name is not a string"
      in
      let* type_ =
        match member "type" json with
        | Some (`String value) -> Ok value
        | Some _ -> param_error ~path "parameter type is not a string"
        | None -> param_error ~path "missing parameter type"
      in
      let* base, suffixes =
        parse_array_suffixes ~path
          ~max_array_length:budget.limits.max_array_length type_
      in
      let* components =
        match member "components" json with
        | None -> Ok []
        | Some (`List values) ->
            mapi_result
              (fun ~index value ->
                parse_param budget
                  ~path:(Printf.sprintf "%s.components[%d]" path index)
                  ~allow_indexed:false value)
              values
        | Some _ -> param_error ~path "components is not an array"
      in
      let* base =
        if base = "tuple" then
          if components = [] then param_error ~path "tuple has no components"
          else Ok "tuple"
        else if components <> [] then
          param_error ~path "components are only valid for a tuple type"
        else validate_base ~path base
      in
      let* indexed = parse_indexed ~path ~allow_indexed json in
      let type_ = base ^ String.concat "" suffixes in
      Ok { name; type_; components; indexed }
  | _ -> param_error ~path "parameter is not an object"

let parse_params budget ~path ~allow_indexed json =
  match json with
  | `List values ->
      mapi_result
        (fun ~index value ->
          parse_param budget
            ~path:(Printf.sprintf "%s[%d]" path index)
            ~allow_indexed value)
        values
  | _ -> param_error ~path "parameters are not an array"

let parse_mutability ~index ~default json =
  match member "stateMutability" json with
  | Some (`String "pure") -> Ok Pure
  | Some (`String "view") -> Ok View
  | Some (`String "nonpayable") -> Ok Nonpayable
  | Some (`String "payable") -> Ok Payable
  | Some (`String value) ->
      entry_error ~index (Printf.sprintf "unknown state mutability %S" value)
  | Some _ -> entry_error ~index "state mutability is not a string"
  | None -> (
      let* payable = member_bool ~index "payable" json in
      let* constant = member_bool ~index "constant" json in
      match (payable, constant) with
      | Some true, _ -> Ok Payable
      | _, Some true -> Ok View
      | _ -> Ok default)

let parse_inputs ~index ~budget ~allow_indexed json =
  let field = "inputs" in
  let value =
    match member field json with Some value -> value | None -> `List []
  in
  parse_params budget
    ~path:(Printf.sprintf "entries[%d].%s" index field)
    ~allow_indexed value

let parse_function ~index ~budget json =
  let* name = required_string ~index "name" json in
  if name = "" then entry_error ~index "function name is empty"
  else
    let* inputs = parse_inputs ~index ~budget ~allow_indexed:false json in
    let outputs_json =
      match member "outputs" json with Some value -> value | None -> `List []
    in
    let* outputs =
      parse_params budget
        ~path:(Printf.sprintf "entries[%d].outputs" index)
        ~allow_indexed:false outputs_json
    in
    let+ state_mutability = parse_mutability ~index ~default:Nonpayable json in
    Function { name; inputs; outputs; state_mutability }

let parse_event ~index ~budget json =
  let* name = required_string ~index "name" json in
  if name = "" then entry_error ~index "event name is empty"
  else
    let* inputs = parse_inputs ~index ~budget ~allow_indexed:true json in
    let* anonymous = member_bool ~index "anonymous" json in
    Ok
      (Event { name; inputs; anonymous = Option.value anonymous ~default:false })

let parse_custom_error ~index ~budget json =
  let* name = required_string ~index "name" json in
  if name = "" then entry_error ~index "error name is empty"
  else
    let+ inputs = parse_inputs ~index ~budget ~allow_indexed:false json in
    Custom_error { name; inputs }

let parse_constructor ~index ~budget json =
  let* inputs = parse_inputs ~index ~budget ~allow_indexed:false json in
  let+ state_mutability = parse_mutability ~index ~default:Nonpayable json in
  Constructor { inputs; state_mutability }

let parse_entry budget ~index json =
  match json with
  | `Assoc _ -> (
      let* kind = required_string ~index "type" json in
      match kind with
      | "function" -> parse_function ~index ~budget json
      | "event" -> parse_event ~index ~budget json
      | "error" -> parse_custom_error ~index ~budget json
      | "constructor" -> parse_constructor ~index ~budget json
      | "fallback" ->
          let+ mutability = parse_mutability ~index ~default:Nonpayable json in
          Fallback mutability
      | "receive" ->
          let+ mutability = parse_mutability ~index ~default:Payable json in
          Receive mutability
      | other ->
          entry_error ~index (Printf.sprintf "unknown entry type %S" other))
  | _ -> entry_error ~index "entry is not an object"

let of_json ?(limits = default_limits) (json : Yojson.Safe.t) :
    (contract, parse_error) result =
  if
    limits.max_bytes < 0 || limits.max_entries < 0 || limits.max_params < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Abi_json.of_json: negative limit";
  match json with
  | `List entries ->
      if List.length entries > limits.max_entries then Error Too_many_entries
      else
        let budget = { limits; params = 0 } in
        let+ entries = mapi_result (parse_entry budget) entries in
        { entries }
  | _ -> Error (Invalid_json "the top-level value is not an array")

let of_string ?(limits = default_limits) text : (contract, parse_error) result =
  if
    limits.max_bytes < 0 || limits.max_entries < 0 || limits.max_params < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Abi_json.of_string: negative limit";
  if String.length text > limits.max_bytes then Error Too_large
  else if Json_bounds.exceeds_depth ~max_depth:limits.max_depth text then
    Error Too_deep
  else
    match Yojson.Safe.from_string text with
    | json -> of_json ~limits json
    | exception Yojson.Json_error message -> Error (Invalid_json message)
    | exception Yojson.End_of_input ->
        Error (Invalid_json "unexpected end of input")
    | exception Stack_overflow -> Error Too_deep

let state_mutability = function
  | Pure -> "pure"
  | View -> "view"
  | Nonpayable -> "nonpayable"
  | Payable -> "payable"

let pp_mutability ppf mutability =
  Format.pp_print_string ppf (state_mutability mutability)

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

let rec equal_param (left : param) (right : param) =
  String.equal left.name right.name
  && String.equal left.type_ right.type_
  && Bool.equal left.indexed right.indexed
  && List.equal equal_param left.components right.components

let equal_mutability (left : mutability) (right : mutability) =
  match (left, right) with
  | Pure, Pure | View, View | Nonpayable, Nonpayable | Payable, Payable -> true
  | _ -> false

let equal_function (left : function_) (right : function_) =
  String.equal left.name right.name
  && List.equal equal_param left.inputs right.inputs
  && List.equal equal_param left.outputs right.outputs
  && equal_mutability left.state_mutability right.state_mutability

let equal_event (left : event) (right : event) =
  String.equal left.name right.name
  && List.equal equal_param left.inputs right.inputs
  && Bool.equal left.anonymous right.anonymous

let equal_custom_error (left : custom_error) (right : custom_error) =
  String.equal left.name right.name
  && List.equal equal_param left.inputs right.inputs

let equal_constructor (left : constructor) (right : constructor) =
  List.equal equal_param left.inputs right.inputs
  && equal_mutability left.state_mutability right.state_mutability

let equal_entry left right =
  match (left, right) with
  | Function left, Function right -> equal_function left right
  | Event left, Event right -> equal_event left right
  | Custom_error left, Custom_error right -> equal_custom_error left right
  | Constructor left, Constructor right -> equal_constructor left right
  | Fallback left, Fallback right -> equal_mutability left right
  | Receive left, Receive right -> equal_mutability left right
  | _ -> false

let equal_contract (left : contract) (right : contract) =
  List.equal equal_entry left.entries right.entries

let pp_param ppf (param : param) =
  if param.name = "" then Format.pp_print_string ppf (canonical_of_param param)
  else Format.fprintf ppf "%s %s" (canonical_of_param param) param.name

let pp_params ppf (params : param list) =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
    pp_param ppf params

let pp_entry ppf = function
  | Function function_ ->
      Format.fprintf ppf "function %a" Format.pp_print_string
        (signature function_)
  | Event event ->
      Format.fprintf ppf "event %a" Format.pp_print_string
        (event_signature event)
  | Custom_error error ->
      Format.fprintf ppf "error %a" Format.pp_print_string
        (error_signature error)
  | Constructor constructor ->
      Format.fprintf ppf "constructor(%a)" pp_params constructor.inputs
  | Fallback mutability ->
      Format.fprintf ppf "fallback %a" pp_mutability mutability
  | Receive mutability ->
      Format.fprintf ppf "receive %a" pp_mutability mutability

let pp_contract ppf (contract : contract) =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_newline ppf ())
    pp_entry ppf contract.entries

let find_functions (contract : contract) name =
  List.filter_map
    (function
      | Function function_ when String.equal function_.name name ->
          Some function_
      | _ -> None)
    contract.entries

let find_events (contract : contract) name =
  List.filter_map
    (function
      | Event event when String.equal event.name name -> Some event | _ -> None)
    contract.entries

let find_errors (contract : contract) name =
  List.filter_map
    (function
      | Custom_error error when String.equal error.name name -> Some error
      | _ -> None)
    contract.entries

let constructors (contract : contract) =
  List.filter_map
    (function Constructor constructor -> Some constructor | _ -> None)
    contract.entries
