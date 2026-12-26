open Wei

type options = { module_name : string }

let default_options module_name = { module_name }

type ty =
  | Address
  | Bool
  | Uint of int
  | Int of int
  | Fixed_bytes of int
  | String
  | Bytes
  | Array of ty
  | Fixed_array of int * ty
  | Tuple of record

and record = { record_name : string; record_fields : (string * ty) list }

type result = No_result | One_result of ty | Tuple_result of ty list * string

type function_binding = {
  function_name : string;
  function_solidity : string;
  function_selector : string;
  function_selector_raw : string;
  function_inputs : (string * ty) list;
  function_result : result;
  function_mutability : string;
}

type event_binding = {
  event_module : string;
  event_inputs : (string * ty * bool) list;
  event_anonymous : bool;
  event_signature : string;
}

type error_binding = {
  error_constructor : string;
  error_fields : (string * ty) list;
  error_selector : string;
  error_witness : string option;
}

type context = {
  mutable records : record list;
  mutable value_names : string list;
  mutable type_names : string list;
  mutable module_names : string list;
  mutable constructor_names : string list;
}

(* Types. *)

let is_small bits = bits >= 8 && bits <= 48 && bits mod 8 = 0

let rec ocaml_type = function
  | Address -> "Wei.Address.t"
  | Bool -> "bool"
  | Uint bits -> if is_small bits then "int" else "Wei.U256.t"
  | Int bits -> if is_small bits then "int" else "Wei.I256.t"
  | Fixed_bytes _ -> "string"
  | String -> "string"
  | Bytes -> "string"
  | Array element -> ocaml_type element ^ " list"
  | Fixed_array (_, element) -> ocaml_type element ^ " list"
  | Tuple record -> record.record_name

let rec witness = function
  | Address -> "Wei.Abi.address"
  | Bool -> "Wei.Abi.bool"
  | Uint 256 -> "Wei.Abi.uint256"
  | Uint bits ->
      if is_small bits then Printf.sprintf "Wei.Abi.Uint_small %d" bits
      else Printf.sprintf "Wei.Abi.Uint %d" bits
  | Int 256 -> "Wei.Abi.int256"
  | Int bits ->
      if is_small bits then Printf.sprintf "Wei.Abi.Int_small %d" bits
      else Printf.sprintf "Wei.Abi.Int %d" bits
  | Fixed_bytes length -> Printf.sprintf "Wei.Abi.Fixed_bytes %d" length
  | String -> "Wei.Abi.string"
  | Bytes -> "Wei.Abi.bytes"
  | Array element -> Printf.sprintf "Wei.Abi.Array (%s)" (witness element)
  | Fixed_array (length, element) ->
      Printf.sprintf "Wei.Abi.Fixed_array (%d, %s)" length (witness element)
  | Tuple record -> record.record_name ^ "_witness"

let is_value_ty = function
  | Address | Bool | Uint _ | Int _ | Fixed_bytes _ -> true
  | String | Bytes | Array _ | Fixed_array _ | Tuple _ -> false

(* Canonical type parsing. *)

let split_suffixes type_ =
  match String.index_opt type_ '[' with
  | None -> (type_, [])
  | Some index -> (
      let base = String.sub type_ 0 index in
      let rec loop position acc =
        if position >= String.length type_ then Some (List.rev acc)
        else if type_.[position] <> '[' then None
        else
          match String.index_from_opt type_ position ']' with
          | None -> None
          | Some close -> (
              let inside =
                String.sub type_ (position + 1) (close - position - 1)
              in
              let suffix =
                if inside = "" then Some `Dynamic
                else
                  match int_of_string_opt inside with
                  | Some length when length > 0 -> Some (`Fixed length)
                  | _ -> None
              in
              match suffix with
              | Some suffix -> loop (close + 1) (suffix :: acc)
              | None -> None)
      in
      match loop index [] with
      | Some suffixes -> (base, suffixes)
      | None -> (type_, []))

let base_type base =
  match base with
  | "address" -> Ok Address
  | "bool" -> Ok Bool
  | "string" -> Ok String
  | "bytes" -> Ok Bytes
  | "function" -> Ok (Fixed_bytes 24)
  | "uint" -> Ok (Uint 256)
  | "int" -> Ok (Int 256)
  | _ when String.length base > 5 && String.sub base 0 5 = "bytes" -> (
      match int_of_string_opt (String.sub base 5 (String.length base - 5)) with
      | Some length when length >= 1 && length <= 32 -> Ok (Fixed_bytes length)
      | _ -> Error (Printf.sprintf "unsupported fixed-bytes type %S" base))
  | _ when String.length base > 4 && String.sub base 0 4 = "uint" -> (
      match int_of_string_opt (String.sub base 4 (String.length base - 4)) with
      | Some bits when bits >= 8 && bits <= 256 && bits mod 8 = 0 ->
          Ok (Uint bits)
      | _ -> Error (Printf.sprintf "unsupported integer type %S" base))
  | _ when String.length base > 3 && String.sub base 0 3 = "int" -> (
      match int_of_string_opt (String.sub base 3 (String.length base - 3)) with
      | Some bits when bits >= 8 && bits <= 256 && bits mod 8 = 0 ->
          Ok (Int bits)
      | _ -> Error (Printf.sprintf "unsupported integer type %S" base))
  | _ -> Error (Printf.sprintf "unsupported ABI type %S" base)

let unique_field_name used name =
  if not (List.mem name used) then name
  else
    let rec loop index =
      let candidate = Printf.sprintf "%s_%d" name index in
      if List.mem candidate used then loop (index + 1) else candidate
    in
    loop 2

let field_label index (param : Abi_json.param) =
  if param.name = "" then Printf.sprintf "arg%d" index
  else Naming.field_name param.name

let find_record context fields =
  List.find_opt (fun record -> record.record_fields = fields) context.records

let unique_type_name context base =
  let rec loop index =
    let candidate =
      if index = 1 then base else Printf.sprintf "%s_%d" base index
    in
    if
      List.mem candidate context.type_names
      || List.mem (candidate ^ "_witness") context.value_names
    then loop (index + 1)
    else candidate
  in
  loop 1

let make_record context path fields =
  match find_record context fields with
  | Some record -> Tuple record
  | None ->
      let joined =
        match path with [] -> "value" | parts -> String.concat "_" parts
      in
      let record_name = unique_type_name context ("struct_" ^ joined) in
      context.type_names <- record_name :: context.type_names;
      context.value_names <- (record_name ^ "_witness") :: context.value_names;
      let record = { record_name; record_fields = fields } in
      context.records <- context.records @ [ record ];
      Tuple record

let rec ty_of_param context path (param : Abi_json.param) =
  let base, suffixes = split_suffixes param.type_ in
  let base_ty =
    if String.equal base "tuple" then
      let used = ref [] in
      let fields =
        List.mapi
          (fun index (component : Abi_json.param) ->
            let label = field_label index component in
            let label = unique_field_name !used label in
            used := label :: !used;
            let ty = ty_of_param context (path @ [ label ]) component in
            (label, ty))
          param.components
      in
      make_record context path fields
    else
      match base_type base with
      | Ok ty -> ty
      | Error message -> invalid_arg message
  in
  List.fold_left
    (fun ty suffix ->
      match suffix with
      | `Dynamic -> Array ty
      | `Fixed length -> Fixed_array (length, ty))
    base_ty suffixes

(* Tuple helpers. *)

let tuple_variables count =
  List.init count (fun index -> Printf.sprintf "wei_v%d" index)

let tuple_type types =
  match types with
  | [ ty ] -> ocaml_type ty
  | types -> "(" ^ String.concat " * " (List.map ocaml_type types) ^ ")"

let tuple_getter index count =
  let variables =
    List.mapi
      (fun position _ ->
        if position = index then Printf.sprintf "wei_v%d" position else "_")
      (List.init count Fun.id)
  in
  Printf.sprintf "fun (%s) -> wei_v%d" (String.concat ", " variables) index

let tuple_make count =
  Printf.sprintf "fun %s -> (%s)"
    (String.concat " " (tuple_variables count))
    (String.concat ", " (tuple_variables count))

let tuple_fields types =
  let count = List.length types in
  let rec loop index = function
    | [] -> "Wei.Abi.Nil"
    | ty :: rest ->
        Printf.sprintf "Wei.Abi.Cons (Wei.Abi.field \"\" (%s) (%s), %s)"
          (witness ty) (tuple_getter index count)
          (loop (index + 1) rest)
  in
  loop 0 types

let tuple_witness types =
  Printf.sprintf "Wei.Abi.tuple \"\" (%s) (%s)" (tuple_fields types)
    (tuple_make (List.length types))

(* Overload naming. *)

let signature_types (function_ : Abi_json.function_) =
  List.map Abi_json.canonical_of_param function_.inputs

let rec fragments_of_type type_ =
  let type_ = String.trim type_ in
  let length = String.length type_ in
  if length >= 2 && String.sub type_ (length - 2) 2 = "[]" then
    fragments_of_type (String.sub type_ 0 (length - 2)) ^ "_array"
  else if length >= 1 && type_.[length - 1] = ']' then
    match String.rindex_opt type_ '[' with
    | Some index ->
        let element = String.sub type_ 0 index in
        let count = String.sub type_ (index + 1) (length - index - 2) in
        fragments_of_type element ^ "_" ^ count
    | None -> "array"
  else if length >= 2 && type_.[0] = '(' && type_.[length - 1] = ')' then
    let inner = String.sub type_ 1 (length - 2) in
    let parts = split_top_level inner in
    Printf.sprintf "tuple%d_%s" (List.length parts)
      (String.concat "_" (List.map fragments_of_type parts))
  else
    String.map
      (fun character ->
        match character with
        | 'A' .. 'Z' -> Char.lowercase_ascii character
        | 'a' .. 'z' | '0' .. '9' | '_' -> character
        | _ -> '_')
      type_

and split_top_level text =
  let rec loop depth start position acc =
    if position >= String.length text then
      List.rev (String.sub text start (position - start) :: acc)
    else
      match text.[position] with
      | '(' -> loop (depth + 1) start (position + 1) acc
      | ')' -> loop (max 0 (depth - 1)) start (position + 1) acc
      | ',' when depth = 0 ->
          loop depth (position + 1) (position + 1)
            (String.sub text start (position - start) :: acc)
      | _ -> loop depth start (position + 1) acc
  in
  loop 0 0 0 []

let common_prefix lists =
  let shortest =
    List.fold_left
      (fun length list -> min length (List.length list))
      max_int lists
  in
  let rec loop index =
    if index >= shortest then index
    else
      let first = List.nth (List.hd lists) index in
      if
        List.for_all
          (fun list ->
            List.length list > index && String.equal (List.nth list index) first)
          lists
      then loop (index + 1)
      else index
  in
  loop 0

let rec drop count list =
  if count <= 0 then list
  else match list with [] -> [] | _ :: rest -> drop (count - 1) rest

let overload_suffix param_types group =
  let common = common_prefix (List.map fst group) in
  match drop common param_types with
  | [] -> ""
  | tail -> "_" ^ String.concat "_" (List.map fragments_of_type tail)

let group_by items =
  List.fold_left
    (fun groups (key, item) ->
      let rec insert prefix = function
        | [] -> List.rev_append prefix [ (key, [ item ]) ]
        | (existing_key, existing) :: rest when String.equal existing_key key ->
            List.rev_append prefix ((existing_key, existing @ [ item ]) :: rest)
        | group :: rest -> insert (group :: prefix) rest
      in
      insert [] groups)
    [] items

let unique_value_name context base =
  let rec loop index =
    let candidate =
      if index = 1 then base else Printf.sprintf "%s_%d" base index
    in
    if List.mem candidate context.value_names then loop (index + 1)
    else begin
      context.value_names <- candidate :: context.value_names;
      candidate
    end
  in
  loop 1

let mutability_parameter = function
  | Abi_json.Pure -> "`Pure"
  | Abi_json.View -> "`View"
  | Abi_json.Nonpayable -> "`Nonpayable"
  | Abi_json.Payable -> "`Payable"

let comment_text text =
  let length = String.length text in
  let buffer = Buffer.create length in
  String.iteri
    (fun index character ->
      match character with
      | '\n' | '\r' -> Buffer.add_char buffer ' '
      | '(' when index + 1 < length && text.[index + 1] = '*' ->
          Buffer.add_string buffer "( "
      | '*' -> Buffer.add_string buffer "* "
      | character -> Buffer.add_char buffer character)
    text;
  Buffer.contents buffer

let header source =
  Printf.sprintf "(* Generated by wei-bindgen from %s. Do not edit. *)\n"
    (comment_text source)

(* Record emission. *)

let type_declaration record =
  let fields =
    List.map
      (fun (name, ty) -> Printf.sprintf "  %s : %s;" name (ocaml_type ty))
      record.record_fields
  in
  Printf.sprintf "type %s = {\n%s\n}\n" record.record_name
    (String.concat "\n" fields)

let record_witness record =
  let fields =
    List.map
      (fun (name, ty) ->
        Printf.sprintf "Wei.Abi.field %S (%s) (fun (value : %s) -> value.%s)"
          name (witness ty) record.record_name name)
      record.record_fields
  in
  let rec cons = function
    | [] -> "Wei.Abi.Nil"
    | field :: rest -> Printf.sprintf "Wei.Abi.Cons (%s, %s)" field (cons rest)
  in
  let parameters = List.map fst record.record_fields in
  let make =
    Printf.sprintf "fun %s -> ({ %s } : %s)"
      (String.concat " " parameters)
      (String.concat "; " parameters)
      record.record_name
  in
  Printf.sprintf "let %s_witness =\n  Wei.Abi.record %S (%s) (%s)\n"
    record.record_name record.record_name (cons fields) make

let record_types context =
  String.concat "\n" (List.map type_declaration context.records)

let record_witnesses context =
  String.concat "\n" (List.map record_witness context.records)

(* Functions. *)

let result_type_and_witness context function_name outputs =
  match outputs with
  | [] -> (No_result, "")
  | [ output ] ->
      (One_result (ty_of_param context [ function_name; "return" ] output), "")
  | outputs ->
      let types =
        List.mapi
          (fun index (output : Abi_json.param) ->
            let label =
              if output.name = "" then Printf.sprintf "return%d" index
              else Naming.field_name output.name
            in
            ty_of_param context [ function_name; label ] output)
          outputs
      in
      let witness_name =
        unique_value_name context (function_name ^ "_return_witness")
      in
      let declaration =
        Printf.sprintf "let %s =\n  %s\n" witness_name (tuple_witness types)
      in
      (Tuple_result (types, witness_name), declaration)

let function_mli binding =
  let inputs =
    List.map (fun (_, ty) -> ocaml_type ty) binding.function_inputs
  in
  let result =
    match binding.function_result with
    | No_result -> "unit"
    | One_result ty -> ocaml_type ty
    | Tuple_result (types, _) -> tuple_type types
  in
  let parameters = String.concat " -> " ("t" :: inputs) in
  Printf.sprintf "val %s :\n  %s ->\n  ([ %s ], %s) Wei.Call.t\n"
    binding.function_name parameters binding.function_mutability result

let function_ml binding =
  let inputs = List.map (fun (name, _) -> name) binding.function_inputs in
  let parameters = String.concat " " ("wei_contract" :: inputs) in
  let witness_list =
    match binding.function_inputs with
    | [] -> "Wei.Abi.[]"
    | inputs ->
        "Wei.Abi.[ "
        ^ String.concat "; " (List.map (fun (_, ty) -> witness ty) inputs)
        ^ " ]"
  in
  let encode =
    match inputs with
    | [] ->
        Printf.sprintf "(fun () -> Wei.Abi.encode_call ~selector:%S %s)"
          binding.function_selector_raw witness_list
    | _ ->
        Printf.sprintf
          "(fun () ->\n\
          \      (Wei.Abi.encode_call ~selector:%S\n\
          \         %s)\n\
          \        %s)"
          binding.function_selector_raw witness_list (String.concat " " inputs)
  in
  let decode =
    match binding.function_result with
    | No_result ->
        "(fun data ->\n\
        \      if data = \"\" then Stdlib.Ok ()\n\
        \      else\n\
        \        Stdlib.Error (Wei.Abi.Trailing_bytes (Stdlib.String.length \
         data)))"
    | One_result ty ->
        Printf.sprintf "(fun data -> Wei.Abi.decode (%s) data)" (witness ty)
    | Tuple_result (_, witness_name) ->
        Printf.sprintf "(fun data -> Wei.Abi.decode_tuple %s data)" witness_name
  in
  Printf.sprintf
    "let %s %s =\n\
    \  Wei.Call.make\n\
    \    ~target:(Wei.Contract.address wei_contract)\n\
    \    ~name:%S\n\
    \    ~selector:%S\n\
    \    ~encode:%s\n\
    \    ~decode:%s\n"
    binding.function_name parameters binding.function_solidity
    binding.function_selector encode decode

let build_functions context (contract : Abi_json.contract) =
  let functions =
    List.filter_map
      (function Abi_json.Function function_ -> Some function_ | _ -> None)
      contract.entries
  in
  let prepared =
    List.map
      (fun (function_ : Abi_json.function_) ->
        (Naming.value_name function_.name, function_))
      functions
  in
  let groups = group_by prepared in
  let bindings = ref [] in
  List.iter
    (fun (base, group) ->
      let function_groups =
        List.map
          (fun (function_ : Abi_json.function_) ->
            (signature_types function_, function_))
          group
      in
      let signatures = List.map fst function_groups in
      let rec has_duplicate = function
        | [] -> false
        | signature :: rest -> List.mem signature rest || has_duplicate rest
      in
      if has_duplicate signatures then
        invalid_arg
          (Printf.sprintf
             "duplicate function signature in the %s overload group" base);
      List.iter
        (fun (param_types, (function_ : Abi_json.function_)) ->
          let suffix = overload_suffix param_types function_groups in
          let name = Naming.value_name (base ^ suffix) in
          if List.mem name context.value_names then
            invalid_arg
              (Printf.sprintf
                 "generated function name %S collides with another binding" name);
          context.value_names <- name :: context.value_names;
          let used = ref [ "wei_contract" ] in
          let inputs =
            List.mapi
              (fun index (param : Abi_json.param) ->
                let label = field_label index param in
                let label = unique_field_name !used label in
                used := label :: !used;
                let ty = ty_of_param context [ name; label ] param in
                (label, ty))
              function_.inputs
          in
          let result, witness_declaration =
            result_type_and_witness context name function_.outputs
          in
          let binding =
            {
              function_name = name;
              function_solidity = function_.name;
              function_selector = Abi_json.selector_hex function_;
              function_selector_raw = Abi_json.selector function_;
              function_inputs = inputs;
              function_result = result;
              function_mutability =
                mutability_parameter function_.state_mutability;
            }
          in
          bindings := (binding, witness_declaration) :: !bindings)
        function_groups)
    groups;
  List.rev !bindings

(* Events. *)

let event_field_type (_, ty, indexed) =
  if indexed && not (is_value_ty ty) then "Wei.Hash.t" else ocaml_type ty

let event_record_type binding =
  match binding.event_inputs with
  | [] -> "type t = unit"
  | inputs ->
      let fields =
        List.map
          (fun ((name, _, _) as input) ->
            Printf.sprintf "  %s : %s;" name (event_field_type input))
          inputs
      in
      Printf.sprintf "type t = {\n%s\n}" (String.concat "\n" fields)

let event_filter_arguments binding =
  List.filter_map
    (fun (name, ty, indexed) ->
      if not indexed then None
      else
        let ty = if is_value_ty ty then ocaml_type ty else "Wei.Hash.t" in
        Some (name, ty))
    binding.event_inputs

let event_mli binding =
  let arguments = event_filter_arguments binding in
  let filter =
    match arguments with
    | [] -> "  val filter : unit -> Wei.Log.filter\n"
    | arguments ->
        let arguments =
          List.map
            (fun (name, ty) -> Printf.sprintf "    ?%s:%s list ->" name ty)
            arguments
        in
        Printf.sprintf "  val filter :\n%s\n    unit -> Wei.Log.filter\n"
          (String.concat "\n" arguments)
  in
  Printf.sprintf
    "module %s : sig\n\
    \  %s\n\n\
     %s\n\
    \  val decode :\n\
    \    Wei.Log.t -> (t, Wei.Event.error) result\n\
     end\n"
    binding.event_module
    (event_record_type binding)
    filter

let event_ml binding =
  let indexed =
    List.filter (fun (_, _, indexed) -> indexed) binding.event_inputs
  in
  let non_indexed =
    List.filter (fun (_, _, indexed) -> not indexed) binding.event_inputs
  in
  let filter_parameters =
    let arguments = event_filter_arguments binding in
    match arguments with
    | [] -> "()"
    | arguments ->
        String.concat " "
          (List.map (fun (name, _) -> Printf.sprintf "?%s" name) arguments)
        ^ " ()"
  in
  let filter_options =
    List.map
      (fun (name, ty, _) ->
        if is_value_ty ty then
          Printf.sprintf
            "(Stdlib.Option.map\n\
            \           (Stdlib.List.map (Wei.Event.indexed_filter (%s))) %s)"
            (witness ty) name
        else name)
      indexed
  in
  let filter =
    Printf.sprintf
      "Wei.Log.filter\n\
      \      ~topics:\n\
      \        (Wei.Event.filter_topics %s[ %s ])\n\
      \      ()"
      (if binding.event_anonymous then ""
       else
         Printf.sprintf "~topic:(Wei.Keccak.hash %S) " binding.event_signature)
      (String.concat ";\n           " filter_options)
  in
  let data_witness =
    match non_indexed with
    | [] | [ _ ] -> None
    | values ->
        let types = List.map (fun (_, ty, _) -> ty) values in
        Some
          (Printf.sprintf "  let wei_data_witness =\n    %s\n"
             (tuple_witness types))
  in
  let source_indexed =
    List.mapi
      (fun index (name, ty, indexed) -> (index, name, ty, indexed))
      binding.event_inputs
    |> List.filter (fun (_, _, _, indexed) -> indexed)
  in
  let topics_name = if indexed = [] then "_wei_topics" else "wei_topics" in
  let topics_binding =
    if binding.event_anonymous then
      Printf.sprintf "    let* %s = Wei.Event.all_topics ~indexed:%d wei_log in"
        topics_name (List.length indexed)
    else
      Printf.sprintf
        "    let* %s =\n\
        \      Wei.Event.indexed_topics ~topic:(Wei.Keccak.hash %S) \
         ~indexed:%d wei_log in"
        topics_name binding.event_signature (List.length indexed)
  in
  let indexed_steps =
    List.mapi
      (fun topic_index (source_index, _, ty, _) ->
        let call =
          if is_value_ty ty then
            Printf.sprintf "Wei.Event.indexed_value (%s) ~index:%d wei_topics"
              (witness ty) topic_index
          else
            Printf.sprintf "Wei.Event.indexed_hash ~index:%d wei_topics"
              topic_index
        in
        Printf.sprintf "    let* wei_value_%d = %s in" source_index call)
      source_indexed
  in
  let data_steps =
    match non_indexed with
    | [] -> [ "    let* () = Wei.Event.check_empty_data wei_log.data in" ]
    | [ (_name, ty, _) ] ->
        let source_index =
          List.mapi
            (fun index (_, _, indexed) -> (index, indexed))
            binding.event_inputs
          |> List.find (fun (_, indexed) -> not indexed)
          |> fst
        in
        [
          Printf.sprintf
            "    let* wei_value_%d = Wei.Event.decode_data (%s) wei_log.data in"
            source_index (witness ty);
        ]
    | values ->
        let source_non_indexed =
          List.mapi
            (fun index (_, _, indexed) -> (index, indexed))
            binding.event_inputs
          |> List.filter (fun (_, indexed) -> not indexed)
        in
        ignore values;
        let variables =
          List.map
            (fun (index, _) -> Printf.sprintf "wei_value_%d" index)
            source_non_indexed
        in
        [
          "    let* wei_data = Wei.Event.decode_data_tuple wei_data_witness \
           wei_log.data in";
          Printf.sprintf "    let (%s) = wei_data in"
            (String.concat ", " variables);
        ]
  in
  let construction =
    match binding.event_inputs with
    | [] -> [ "    Stdlib.Ok ()" ]
    | inputs ->
        let fields =
          List.mapi
            (fun index (name, _, _) ->
              Printf.sprintf "      %s = wei_value_%d;" name index)
            inputs
        in
        [ "    Stdlib.Ok {"; String.concat "\n" fields; "    }" ]
  in
  let body =
    String.concat "\n"
      ((topics_binding :: indexed_steps) @ data_steps @ construction)
  in
  Printf.sprintf
    "module %s = struct\n\
    \  %s\n\
     %s\n\
    \  let filter %s =\n\
     %s\n\
    \  let decode wei_log =\n\
    \    let ( let* ) = Stdlib.Result.bind in\n\
     %s\n\
     end\n"
    binding.event_module
    (event_record_type binding)
    (match data_witness with None -> "" | Some witness -> "\n" ^ witness)
    filter_parameters filter body

let build_events context (contract : Abi_json.contract) =
  let events =
    List.filter_map
      (function Abi_json.Event event -> Some event | _ -> None)
      contract.entries
  in
  let prepared =
    List.map
      (fun (event : Abi_json.event) -> (Naming.value_name event.name, event))
      events
  in
  let groups = group_by prepared in
  let bindings = ref [] in
  List.iter
    (fun (base, group) ->
      let event_groups =
        List.map
          (fun (event : Abi_json.event) ->
            (List.map Abi_json.canonical_of_param event.inputs, event))
          group
      in
      let signatures = List.map fst event_groups in
      let rec has_duplicate = function
        | [] -> false
        | signature :: rest -> List.mem signature rest || has_duplicate rest
      in
      if has_duplicate signatures then
        invalid_arg
          (Printf.sprintf "duplicate event signature in the %s overload group"
             base);
      List.iter
        (fun (param_types, (event : Abi_json.event)) ->
          let suffix = overload_suffix param_types event_groups in
          let module_name = Naming.module_name (base ^ suffix) in
          if List.mem module_name context.module_names then
            invalid_arg
              (Printf.sprintf
                 "generated event module %S collides with another binding"
                 module_name);
          context.module_names <- module_name :: context.module_names;
          let indexed_count =
            List.fold_left
              (fun count (param : Abi_json.param) ->
                if param.indexed then count + 1 else count)
              0 event.inputs
          in
          let maximum = if event.anonymous then 4 else 3 in
          if indexed_count > maximum then
            invalid_arg
              (Printf.sprintf
                 "event %S has %d indexed parameters, but a%s event can have \
                  at most %d"
                 event.name indexed_count
                 (if event.anonymous then "n anonymous" else " non-anonymous")
                 maximum);
          let used = ref [] in
          let inputs =
            List.mapi
              (fun index (param : Abi_json.param) ->
                let label = field_label index param in
                let label = unique_field_name !used label in
                used := label :: !used;
                let ty = ty_of_param context [ base; label ] param in
                (label, ty, param.indexed))
              event.inputs
          in
          bindings :=
            {
              event_module = module_name;
              event_inputs = inputs;
              event_anonymous = event.anonymous;
              event_signature = Abi_json.event_signature event;
            }
            :: !bindings)
        event_groups)
    groups;
  List.rev !bindings

(* Errors. *)

let error_type bindings =
  let constructors =
    List.map
      (fun binding ->
        match binding.error_fields with
        | [] -> Printf.sprintf "  | %s" binding.error_constructor
        | fields ->
            let fields =
              List.map
                (fun (name, ty) ->
                  Printf.sprintf "      %s : %s;" name (ocaml_type ty))
                fields
            in
            Printf.sprintf "  | %s of {\n%s\n    }" binding.error_constructor
              (String.concat "\n" fields))
      bindings
  in
  Printf.sprintf "type error =\n%s\n  | Unknown of Wei.Error.revert\n"
    (String.concat "\n" constructors)

let error_witnesses bindings =
  List.filter_map
    (fun binding ->
      match binding.error_witness with
      | None -> None
      | Some name ->
          let types = List.map snd binding.error_fields in
          Some (Printf.sprintf "let %s =\n  %s\n" name (tuple_witness types)))
    bindings

let error_ml bindings =
  let witnesses = error_witnesses bindings in
  let branches =
    List.map
      (fun binding ->
        let construct =
          match (binding.error_fields, binding.error_witness) with
          | [], _ ->
              Printf.sprintf
                "        if data = \"\" then %s else Unknown revert"
                binding.error_constructor
          | fields, Some witness ->
              let names = List.map fst fields in
              let values =
                List.mapi (fun index _ -> Printf.sprintf "wei_v%d" index) fields
              in
              let pattern = String.concat ", " values in
              let assignments =
                List.map2
                  (fun name value -> Printf.sprintf "%s = %s" name value)
                  names values
              in
              Printf.sprintf
                "        (match Wei.Abi.decode_tuple %s data with\n\
                \        | Stdlib.Ok (%s) -> %s { %s }\n\
                \        | Stdlib.Error _ -> Unknown revert)"
                witness pattern binding.error_constructor
                (String.concat "; " assignments)
          | [ (name, ty) ], None ->
              Printf.sprintf
                "        (match Wei.Abi.decode (%s) data with\n\
                \        | Stdlib.Ok value -> %s { %s = value }\n\
                \        | Stdlib.Error _ -> Unknown revert)"
                (witness ty) binding.error_constructor name
          | _, None ->
              Printf.sprintf
                "        (match Wei.Abi.decode (Wei.Abi.tuple \"\" Wei.Abi.Nil \
                 ()) data with | Stdlib.Ok () -> %s | Stdlib.Error _ -> \
                 Unknown revert)"
                binding.error_constructor
        in
        Printf.sprintf "      | %S ->\n%s" binding.error_selector construct)
      bindings
  in
  Printf.sprintf
    "%s%s\n\n\
     let decode_error revert =\n\
    \  match revert with\n\
    \  | Wei.Error.Custom { selector; data } -> (\n\
    \      ignore data;\n\
    \      match Wei.Hex.encode selector with\n\
     %s\n\
    \      | _ -> Unknown revert)\n\
    \  | _ -> Unknown revert\n"
    (match witnesses with
    | [] -> ""
    | witnesses -> String.concat "\n" witnesses ^ "\n")
    (error_type bindings)
    (String.concat "\n" branches)

let selector_collisions bindings =
  let rec loop seen = function
    | [] -> ()
    | (selector, name) :: rest ->
        (match List.assoc_opt selector seen with
        | Some other when other <> name ->
            invalid_arg
              (Printf.sprintf
                 "the custom errors %S and %S have the same four-byte selector \
                  %s"
                 other name selector)
        | _ -> ());
        loop ((selector, name) :: seen) rest
  in
  loop []
    (List.map
       (fun binding -> (binding.error_selector, binding.error_constructor))
       bindings)

let build_errors context (contract : Abi_json.contract) =
  let errors =
    List.filter_map
      (function Abi_json.Custom_error error -> Some error | _ -> None)
      contract.entries
  in
  let prepared =
    List.map
      (fun (error : Abi_json.custom_error) ->
        (Naming.value_name error.name, error))
      errors
  in
  let groups = group_by prepared in
  let bindings = ref [] in
  List.iter
    (fun (base, group) ->
      let error_groups =
        List.map
          (fun (error : Abi_json.custom_error) ->
            (List.map Abi_json.canonical_of_param error.inputs, error))
          group
      in
      let signatures = List.map fst error_groups in
      let rec has_duplicate = function
        | [] -> false
        | signature :: rest -> List.mem signature rest || has_duplicate rest
      in
      if has_duplicate signatures then
        invalid_arg
          (Printf.sprintf "duplicate custom error signature in the %s group"
             base);
      List.iter
        (fun (param_types, (error : Abi_json.custom_error)) ->
          let suffix = overload_suffix param_types error_groups in
          let constructor = Naming.constructor_name (base ^ suffix) in
          if List.mem constructor context.constructor_names then
            invalid_arg
              (Printf.sprintf
                 "generated error constructor %S collides with another binding"
                 constructor);
          context.constructor_names <- constructor :: context.constructor_names;
          let used = ref [] in
          let fields =
            List.mapi
              (fun index (param : Abi_json.param) ->
                let label = field_label index param in
                let label = unique_field_name !used label in
                used := label :: !used;
                let ty = ty_of_param context [ base; label ] param in
                (label, ty))
              error.inputs
          in
          let witness =
            match fields with
            | [] | [ _ ] -> None
            | _ -> Some (unique_value_name context (base ^ "_error_witness"))
          in
          bindings :=
            {
              error_constructor = constructor;
              error_fields = fields;
              error_selector = Wei.Hex.encode (Abi_json.error_selector error);
              error_witness = witness;
            }
            :: !bindings)
        error_groups)
    groups;
  let bindings = List.rev !bindings in
  selector_collisions bindings;
  bindings

(* Assembly. *)

let assemble_mli event_bindings function_bindings error_bindings =
  let functions =
    String.concat "\n" (List.map function_mli function_bindings)
  in
  let events = String.concat "\n" (List.map event_mli event_bindings) in
  let errors = error_type error_bindings in
  Printf.sprintf
    "\n\
     (** A typed binding for one contract. *)\n\n\
     type t\n\n\
     val at : Wei.Address.t -> t\n\
     (** [at address] is the contract at [address]. *)\n\n\
     %s\n\
     %s\n\
     %sval decode_error : Wei.Error.revert -> error\n\
     (** [decode_error revert] decodes a custom error from this contract. \
     Standard [Error(string)] and [Panic(uint256)] reverts, and malformed \
     payloads, become [Unknown]. *)\n"
    functions events errors

let assemble_ml event_bindings function_bindings error_bindings =
  let return_witnesses =
    String.concat "\n"
      (List.filter_map
         (fun (_, witness) -> if witness = "" then None else Some witness)
         function_bindings)
  in
  let functions =
    String.concat "\n"
      (List.map (fun (binding, _) -> function_ml binding) function_bindings)
  in
  let events = String.concat "\n" (List.map event_ml event_bindings) in
  let errors = error_ml error_bindings in
  Printf.sprintf
    "\ntype t = Wei.Contract.t\n\nlet at = Wei.Contract.at\n\n%s\n%s\n%s\n%s"
    return_witnesses functions events errors

let valid_module_name name =
  name <> ""
  && (match name.[0] with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false)
  && not
       (String.exists
          (fun character ->
            not
              (match character with
              | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
              | _ -> false))
          name)

let check_identifier ~kind name =
  if not (Naming.is_solidity_identifier name) then
    invalid_arg (Printf.sprintf "invalid Solidity %s identifier %S" kind name)

let rec check_param_identifiers ~context (param : Abi_json.param) =
  if param.name <> "" && not (Naming.is_solidity_identifier param.name) then
    invalid_arg
      (Printf.sprintf "invalid Solidity parameter identifier %S in %s"
         param.name context);
  List.iter (check_param_identifiers ~context) param.components

let validate_contract_identifiers (contract : Abi_json.contract) =
  List.iter
    (function
      | Abi_json.Function function_ ->
          check_identifier ~kind:"function" function_.name;
          let context = Printf.sprintf "function %S" function_.name in
          List.iter (check_param_identifiers ~context) function_.inputs;
          List.iter (check_param_identifiers ~context) function_.outputs
      | Abi_json.Event event ->
          check_identifier ~kind:"event" event.name;
          let context = Printf.sprintf "event %S" event.name in
          List.iter (check_param_identifiers ~context) event.inputs
      | Abi_json.Custom_error error ->
          check_identifier ~kind:"error" error.name;
          let context = Printf.sprintf "error %S" error.name in
          List.iter (check_param_identifiers ~context) error.inputs
      | Abi_json.Constructor constructor ->
          List.iter
            (check_param_identifiers ~context:"constructor")
            constructor.inputs
      | Abi_json.Fallback _ | Abi_json.Receive _ -> ())
    contract.entries

let generate options (source : Abi_source.t) =
  if not (valid_module_name options.module_name) then
    Error
      (Bindgen_error.Generate
         (Printf.sprintf
            "the module name %S is not a valid OCaml file base name"
            options.module_name))
  else
    let context =
      {
        records = [];
        value_names = [ "at"; "decode_error" ];
        type_names = [ "t"; "error" ];
        module_names = [];
        constructor_names = [ "Unknown" ];
      }
    in
    match
      try
        validate_contract_identifiers source.abi;
        let functions = build_functions context source.abi in
        let events = build_events context source.abi in
        let errors = build_errors context source.abi in
        Ok (functions, events, errors)
      with
      | Invalid_argument message -> Error (Bindgen_error.Generate message)
      | Failure message -> Error (Bindgen_error.Generate message)
    with
    | Error _ as error -> error
    | Ok (functions, events, errors) ->
        let record_types = record_types context in
        let record_witnesses = record_witnesses context in
        let mli =
          header source.source ^ "\n" ^ record_types ^ "\n"
          ^ assemble_mli events (List.map fst functions) errors
        in
        let ml =
          header source.source ^ "\n" ^ record_types ^ "\n" ^ record_witnesses
          ^ "\n"
          ^ assemble_ml events functions errors
        in
        Ok (ml, mli)
