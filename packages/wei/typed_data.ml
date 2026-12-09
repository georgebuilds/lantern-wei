(* EIP-712 typed data.

   The typed API reuses [Abi.Record] descriptors: a record's name is the
   EIP-712 struct name, its field names are the member names, and its field
   witnesses produce the member types. The dynamic API parses the
   [eth_signTypedData_v4] JSON form and hashes it without a typed descriptor. *)

type domain = {
  name : string option;
  version : string option;
  chain_id : U256.t option;
  verifying_contract : Address.t option;
  salt : Hash.t option;
}

type 'a t = { descriptor : 'a Abi.ty }

type error =
  | Invalid_json of string
  | Too_large
  | Too_deep
  | Too_many_types
  | Too_many_fields
  | Too_many_values
  | Missing_field of { type_ : string; field : string }
  | Missing_type of string
  | Unknown_type of string
  | Invalid_type of string
  | Cyclic_type of string
  | Invalid_value of { path : string; reason : string }
  | Not_a_struct

exception Invalid of error

let invalid error = raise (Invalid error)

let pp_error ppf = function
  | Invalid_json message ->
      Format.fprintf ppf "invalid EIP-712 JSON: %s" message
  | Too_large -> Format.pp_print_string ppf "EIP-712 JSON is too large"
  | Too_deep -> Format.pp_print_string ppf "EIP-712 data is too deep"
  | Too_many_types -> Format.pp_print_string ppf "too many EIP-712 types"
  | Too_many_fields -> Format.pp_print_string ppf "too many EIP-712 fields"
  | Too_many_values ->
      Format.pp_print_string ppf "too many EIP-712 array values"
  | Missing_field { type_; field } ->
      Format.fprintf ppf "%s is missing field %S" type_ field
  | Missing_type name -> Format.fprintf ppf "missing EIP-712 type %S" name
  | Unknown_type name -> Format.fprintf ppf "unknown EIP-712 type %S" name
  | Invalid_type name -> Format.fprintf ppf "invalid EIP-712 type %S" name
  | Cyclic_type name -> Format.fprintf ppf "cyclic EIP-712 type %S" name
  | Invalid_value { path; reason } -> Format.fprintf ppf "%s: %s" path reason
  | Not_a_struct ->
      Format.pp_print_string ppf "the descriptor is not a named struct"

let zeros count = String.make count '\000'
let keccak_bytes text = Keccak.hash text |> Hash.to_bytes
let keccak_bytes_hash text = Keccak.hash text

let word_of_bool value =
  U256.to_be_bytes (if value then U256.one else U256.zero)

let valid_bits bits = bits >= 8 && bits <= 256 && bits mod 8 = 0
let valid_fixed_bytes length = length >= 1 && length <= 32

let is_identifier text =
  let is_start = function
    | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
    | _ -> false
  in
  let is_rest = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  String.length text > 0 && is_start text.[0] && String.for_all is_rest text

(* Typed descriptors. *)

let rec type_of_descriptor : type a. a Abi.ty -> string = function
  | Abi.Address -> "address"
  | Abi.Bool -> "bool"
  | Abi.Uint bits -> "uint" ^ string_of_int bits
  | Abi.Int bits -> "int" ^ string_of_int bits
  | Abi.Uint_small bits -> "uint" ^ string_of_int bits
  | Abi.Int_small bits -> "int" ^ string_of_int bits
  | Abi.Fixed_bytes length -> "bytes" ^ string_of_int length
  | Abi.String -> "string"
  | Abi.Bytes -> "bytes"
  | Abi.Array element -> type_of_descriptor element ^ "[]"
  | Abi.Fixed_array (count, element) ->
      type_of_descriptor element ^ "[" ^ string_of_int count ^ "]"
  | Abi.Record { record_name; _ } -> record_name

let rec validate_descriptor : type a. string -> a Abi.ty -> unit =
 fun path ty ->
  match ty with
  | Abi.Address | Abi.Bool | Abi.String | Abi.Bytes -> ()
  | Abi.Uint bits | Abi.Uint_small bits ->
      if not (valid_bits bits) then invalid (Invalid_type path)
  | Abi.Int bits | Abi.Int_small bits ->
      if not (valid_bits bits) then invalid (Invalid_type path)
  | Abi.Fixed_bytes length ->
      if not (valid_fixed_bytes length) then invalid (Invalid_type path)
  | Abi.Array element -> validate_descriptor path element
  | Abi.Fixed_array (count, element) ->
      if count <= 0 then invalid (Invalid_type path);
      validate_descriptor path element
  | Abi.Record { record_name; record_tuple; record_fields; _ } ->
      if record_tuple || not (is_identifier record_name) then
        invalid (Invalid_type record_name);
      validate_fields record_name record_fields

and validate_fields : type r k. string -> (r, k) Abi.fields -> unit =
 fun path fields ->
  match fields with
  | Abi.Nil -> ()
  | Abi.Cons (field, rest) ->
      if not (is_identifier field.Abi.field_name) then
        invalid (Invalid_type (path ^ "." ^ field.Abi.field_name));
      validate_descriptor (path ^ "." ^ field.Abi.field_name) field.Abi.field_ty;
      validate_fields path rest

let rec field_definitions : type r k. (r, k) Abi.fields -> string list =
 fun fields ->
  match fields with
  | Abi.Nil -> []
  | Abi.Cons (field, rest) ->
      (type_of_descriptor field.Abi.field_ty ^ " " ^ field.Abi.field_name)
      :: field_definitions rest

let collect_records ty =
  let primary =
    match Abi.record_name ty with
    | Some name when name <> "" -> name
    | _ -> invalid Not_a_struct
  in
  let table = Hashtbl.create 8 in
  let primary_definition = ref None in
  let rec collect : type a. a Abi.ty -> unit = function
    | Abi.Record { record_name; record_fields; _ } ->
        let definition =
          record_name ^ "("
          ^ String.concat "," (field_definitions record_fields)
          ^ ")"
        in
        if record_name = primary then primary_definition := Some definition;
        (if record_name <> primary then
           match Hashtbl.find_opt table record_name with
           | Some existing when not (String.equal existing definition) ->
               invalid
                 (Invalid_type ("conflicting definitions for " ^ record_name))
           | Some _ -> ()
           | None -> Hashtbl.add table record_name definition);
        iter_fields record_fields
    | Abi.Array element -> collect element
    | Abi.Fixed_array (_, element) -> collect element
    | _ -> ()
  and iter_fields : type r k. (r, k) Abi.fields -> unit =
   fun fields ->
    match fields with
    | Abi.Nil -> ()
    | Abi.Cons (field, rest) ->
        collect field.Abi.field_ty;
        iter_fields rest
  in
  collect ty;
  let definition =
    match !primary_definition with
    | Some definition -> definition
    | None -> invalid Not_a_struct
  in
  (definition, table)

let encode_type ty =
  let primary_definition, table = collect_records ty in
  let dependencies =
    Hashtbl.to_seq_keys table |> List.of_seq |> List.sort String.compare
  in
  String.concat ""
    (primary_definition
    :: List.map (fun name -> Hashtbl.find table name) dependencies)

let type_hash ty = Keccak.hash (encode_type ty)

let rec encode_value : type a. int -> a Abi.ty -> a -> string =
 fun depth ty value ->
  match ty with
  | Abi.Address -> zeros 12 ^ Address.to_bytes value
  | Abi.Bool -> word_of_bool value
  | Abi.Uint bits ->
      let limit = Z.shift_left Z.one bits in
      let number = U256.to_z value in
      if Z.compare number limit >= 0 then
        invalid (Invalid_value { path = "value"; reason = "uint overflow" });
      U256.to_be_bytes value
  | Abi.Uint_small bits ->
      let limit = Z.shift_left Z.one bits in
      let number = Z.of_int value in
      if Z.sign number < 0 || Z.compare number limit >= 0 then
        invalid (Invalid_value { path = "value"; reason = "uint overflow" });
      U256.to_be_bytes (U256.of_z number |> Result.get_ok)
  | Abi.Int bits ->
      let limit = Z.shift_left Z.one (bits - 1) in
      let number = I256.to_z value in
      if Z.compare number (Z.neg limit) < 0 || Z.compare number limit >= 0 then
        invalid (Invalid_value { path = "value"; reason = "int overflow" });
      I256.to_be_bytes value
  | Abi.Int_small bits ->
      let limit = Z.shift_left Z.one (bits - 1) in
      let number = Z.of_int value in
      if Z.compare number (Z.neg limit) < 0 || Z.compare number limit >= 0 then
        invalid (Invalid_value { path = "value"; reason = "int overflow" });
      I256.to_be_bytes (I256.of_z number |> Result.get_ok)
  | Abi.Fixed_bytes length ->
      if String.length value <> length then
        invalid
          (Invalid_value
             { path = "value"; reason = "fixed bytes length mismatch" });
      value ^ zeros (32 - length)
  | Abi.String -> keccak_bytes value
  | Abi.Bytes -> keccak_bytes value
  | Abi.Array element ->
      if depth > 32 then invalid Too_deep;
      keccak_bytes
        (String.concat "" (List.map (encode_value (depth + 1) element) value))
  | Abi.Fixed_array (count, element) ->
      if List.length value <> count then
        invalid
          (Invalid_value
             { path = "value"; reason = "fixed array length mismatch" });
      if depth > 32 then invalid Too_deep;
      keccak_bytes
        (String.concat "" (List.map (encode_value (depth + 1) element) value))
  | Abi.Record _ ->
      if depth > 32 then invalid Too_deep;
      encode_struct (depth + 1) ty value

and encode_struct : type a. int -> a Abi.ty -> a -> string =
 fun depth ty value ->
  match ty with
  | Abi.Record { record_fields; _ } ->
      let data = encode_fields (depth + 1) record_fields value in
      keccak_bytes (Hash.to_bytes (type_hash ty) ^ data)
  | _ -> invalid Not_a_struct

and encode_fields : type r k. int -> (r, k) Abi.fields -> r -> string =
 fun depth fields value ->
  match fields with
  | Abi.Nil -> ""
  | Abi.Cons (field, rest) ->
      encode_value depth field.Abi.field_ty (field.Abi.field_get value)
      ^ encode_fields depth rest value

let domain_separator domain =
  let fields = ref [] in
  let add name type_ encoded =
    fields := List.cons (name, type_, encoded) !fields
  in
  Option.iter
    (fun value -> add "name" "string" (keccak_bytes value))
    domain.name;
  Option.iter
    (fun value -> add "version" "string" (keccak_bytes value))
    domain.version;
  Option.iter
    (fun value -> add "chainId" "uint256" (U256.to_be_bytes value))
    domain.chain_id;
  Option.iter
    (fun value ->
      add "verifyingContract" "address" (zeros 12 ^ Address.to_bytes value))
    domain.verifying_contract;
  Option.iter
    (fun value -> add "salt" "bytes32" (Hash.to_bytes value))
    domain.salt;
  let fields = List.rev !fields in
  let type_string =
    "EIP712Domain("
    ^ String.concat ","
        (List.map (fun (name, type_, _) -> type_ ^ " " ^ name) fields)
    ^ ")"
  in
  let data =
    String.concat "" (List.map (fun (_, _, encoded) -> encoded) fields)
  in
  keccak_bytes_hash (Hash.to_bytes (keccak_bytes_hash type_string) ^ data)

let hash_struct descriptor value =
  encode_struct 0 descriptor.descriptor value |> Hash.of_bytes |> Result.get_ok

let hash domain descriptor value =
  keccak_bytes_hash
    ("\x19\x01"
    ^ Hash.to_bytes (domain_separator domain)
    ^ Hash.to_bytes (hash_struct descriptor value))

let of_abi descriptor =
  try
    (match Abi.record_name descriptor with
    | Some name when name <> "" -> ()
    | _ -> invalid Not_a_struct);
    validate_descriptor "record" descriptor;
    Ok { descriptor }
  with Invalid error -> Error error

(* Dynamic JSON parsing. *)

type dynamic = {
  dynamic_domain_separator : Hash.t;
  dynamic_message_hash : Hash.t;
  dynamic_hash : Hash.t;
}

type limits = {
  max_bytes : int;
  max_types : int;
  max_fields : int;
  max_array_length : int;
  max_depth : int;
}

let default_limits =
  {
    max_bytes = 1024 * 1024;
    max_types = 256;
    max_fields = 4096;
    max_array_length = 100_000;
    max_depth = 32;
  }

let json_string ~path = function
  | `String value -> value
  | _ -> invalid (Invalid_value { path; reason = "expected a string" })

let json_list ~path = function
  | `List values -> values
  | _ -> invalid (Invalid_value { path; reason = "expected an array" })

let json_object ~path = function
  | `Assoc fields -> fields
  | _ -> invalid (Invalid_value { path; reason = "expected an object" })

type base_type = Builtin of string | Custom of string
type parsed_type = { base : base_type; dimensions : int option list }

type dynamic_field = {
  dynamic_field_name : string;
  dynamic_field_type : string;
  dynamic_field_parsed : parsed_type;
}

type dynamic_def = {
  dynamic_def_name : string;
  dynamic_def_fields : dynamic_field list;
}

let canonical_base base dimensions =
  base
  ^ String.concat ""
      (List.map
         (function
           | None -> "[]" | Some count -> "[" ^ string_of_int count ^ "]")
         dimensions)

let parse_dimensions ~path ~max_array_length text =
  let length = String.length text in
  let rec loop position dimensions =
    if position < 0 || text.[position] <> ']' then
      (String.sub text 0 (position + 1), dimensions)
    else
      match String.rindex_from_opt text (position - 1) '[' with
      | None ->
          invalid (Invalid_value { path; reason = "array suffix is malformed" })
      | Some start ->
          let inside = String.sub text (start + 1) (position - start - 1) in
          let dimension =
            if inside = "" then None
            else if
              (String.length inside > 1 && inside.[0] = '0')
              || not
                   (String.for_all
                      (function '0' .. '9' -> true | _ -> false)
                      inside)
            then
              invalid
                (Invalid_value
                   { path; reason = "fixed array length is malformed" })
            else
              match int_of_string_opt inside with
              | Some count when count > 0 && count <= max_array_length ->
                  Some count
              | _ ->
                  invalid
                    (Invalid_value
                       { path; reason = "fixed array length is out of range" })
          in
          loop (start - 1) (dimension :: dimensions)
  in
  if length = 0 then invalid (Invalid_value { path; reason = "empty type" })
  else loop (length - 1) []

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let digits_only text =
  String.length text > 0
  && String.for_all (function '0' .. '9' -> true | _ -> false) text

let builtin base =
  if base = "uint" then Some "uint256"
  else if base = "int" then Some "int256"
  else if base = "address" || base = "bool" || base = "string" || base = "bytes"
  then Some base
  else if starts_with "bytes" base then
    let digits = String.sub base 5 (String.length base - 5) in
    if digits_only digits && String.length digits <= 2 then
      let length = int_of_string digits in
      if valid_fixed_bytes length then Some base else None
    else None
  else if starts_with "uint" base then
    let digits = String.sub base 4 (String.length base - 4) in
    if
      digits_only digits
      && String.length digits <= 3
      && valid_bits (int_of_string digits)
    then Some base
    else None
  else if starts_with "int" base then
    let digits = String.sub base 3 (String.length base - 3) in
    if
      digits_only digits
      && String.length digits <= 3
      && valid_bits (int_of_string digits)
    then Some base
    else None
  else None

let parse_type ~env ~path ~max_array_length text =
  let base_text, dimensions = parse_dimensions ~path ~max_array_length text in
  let base =
    match builtin base_text with
    | Some canonical -> Builtin canonical
    | None ->
        if List.exists (fun def -> def.dynamic_def_name = base_text) env then
          Custom base_text
        else if
          starts_with "uint" base_text
          || starts_with "int" base_text
          || starts_with "bytes" base_text
        then invalid (Invalid_type base_text)
        else if not (is_identifier base_text) then
          invalid (Invalid_type base_text)
        else invalid (Unknown_type base_text)
  in
  let canonical =
    match base with
    | Builtin name -> canonical_base name dimensions
    | Custom name -> canonical_base name dimensions
  in
  ({ base; dimensions }, canonical)

let find_def env name =
  match List.find_opt (fun def -> def.dynamic_def_name = name) env with
  | Some def -> def
  | None -> invalid (Unknown_type name)

let definition def =
  def.dynamic_def_name ^ "("
  ^ String.concat ","
      (List.map
         (fun field ->
           field.dynamic_field_type ^ " " ^ field.dynamic_field_name)
         def.dynamic_def_fields)
  ^ ")"

let encode_type_dynamic env name =
  let dependencies = Hashtbl.create 8 in
  let rec collect visiting current =
    if List.mem current visiting then invalid (Cyclic_type current);
    let def = find_def env current in
    List.iter
      (fun field ->
        match field.dynamic_field_parsed.base with
        | Builtin _ -> ()
        | Custom nested ->
            if nested = name then invalid (Cyclic_type nested);
            if not (Hashtbl.mem dependencies nested) then (
              Hashtbl.add dependencies nested ();
              collect (current :: visiting) nested))
      def.dynamic_def_fields
  in
  collect [] name;
  let dependency_names =
    Hashtbl.to_seq_keys dependencies |> List.of_seq |> List.sort String.compare
  in
  String.concat ""
    (definition (find_def env name)
    :: List.map (fun name -> definition (find_def env name)) dependency_names)

let type_hash_dynamic env name =
  keccak_bytes_hash (encode_type_dynamic env name)

let integer_text ~path = function
  | `Int value -> string_of_int value
  | `Intlit value -> value
  | `String value -> value
  | _ -> invalid (Invalid_value { path; reason = "expected an integer" })

let rec encode_dynamic_value env ~limits ~path ~depth parsed json =
  match parsed.dimensions with
  | [] -> encode_dynamic_base env ~limits ~path ~depth parsed.base json
  | dimension :: rest ->
      if depth >= limits.max_depth then invalid Too_deep;
      let values = json_list ~path json in
      (match dimension with
      | Some count when List.length values <> count ->
          invalid
            (Invalid_value
               { path; reason = "fixed array length does not match the type" })
      | Some _ -> ()
      | None ->
          if List.length values > limits.max_array_length then
            invalid Too_many_values);
      let element = { parsed with dimensions = rest } in
      let encoded =
        List.mapi
          (fun index value ->
            encode_dynamic_value env ~limits
              ~path:(Printf.sprintf "%s[%d]" path index)
              ~depth:(depth + 1) element value)
          values
      in
      keccak_bytes (String.concat "" encoded)

and encode_dynamic_base env ~limits ~path ~depth base json =
  match base with
  | Custom name ->
      let def = find_def env name in
      let fields = json_object ~path json in
      let type_hash = type_hash_dynamic env name in
      let data = Buffer.create 256 in
      List.iter
        (fun field ->
          let value =
            match List.assoc_opt field.dynamic_field_name fields with
            | Some value -> value
            | None ->
                invalid
                  (Missing_field
                     { type_ = name; field = field.dynamic_field_name })
          in
          Buffer.add_string data
            (encode_dynamic_value env ~limits
               ~path:(path ^ "." ^ field.dynamic_field_name)
               ~depth:(depth + 1) field.dynamic_field_parsed value))
        def.dynamic_def_fields;
      keccak_bytes (Hash.to_bytes type_hash ^ Buffer.contents data)
  | Builtin name -> (
      match name with
      | "address" ->
          let text = json_string ~path json in
          let address =
            match Address.of_string text with
            | Ok address -> address
            | Error _ ->
                invalid (Invalid_value { path; reason = "invalid address" })
          in
          zeros 12 ^ Address.to_bytes address
      | "bool" -> (
          match json with
          | `Bool value -> word_of_bool value
          | _ -> invalid (Invalid_value { path; reason = "expected a boolean" })
          )
      | "string" -> json_string ~path json |> keccak_bytes
      | "bytes" -> (
          let text = json_string ~path json in
          match Hex.decode text with
          | Ok bytes -> keccak_bytes bytes
          | Error _ ->
              invalid (Invalid_value { path; reason = "invalid bytes" }))
      | _ when String.length name > 5 && String.sub name 0 5 = "bytes" -> (
          let length =
            int_of_string (String.sub name 5 (String.length name - 5))
          in
          let text = json_string ~path json in
          match Hex.decode text with
          | Ok bytes when String.length bytes = length ->
              bytes ^ zeros (32 - length)
          | Ok _ ->
              invalid
                (Invalid_value
                   {
                     path;
                     reason = "fixed bytes length does not match the type";
                   })
          | Error _ ->
              invalid (Invalid_value { path; reason = "invalid fixed bytes" }))
      | _ when String.length name > 4 && String.sub name 0 4 = "uint" -> (
          let bits =
            int_of_string (String.sub name 4 (String.length name - 4))
          in
          let text = integer_text ~path json in
          match U256.of_string text with
          | Error _ ->
              invalid
                (Invalid_value { path; reason = "invalid unsigned integer" })
          | Ok value ->
              let limit = Z.shift_left Z.one bits in
              if Z.compare (U256.to_z value) limit >= 0 then
                invalid
                  (Invalid_value { path; reason = "unsigned integer overflow" });
              U256.to_be_bytes value)
      | _ when String.length name > 3 && String.sub name 0 3 = "int" -> (
          let bits =
            int_of_string (String.sub name 3 (String.length name - 3))
          in
          let text = integer_text ~path json in
          match I256.of_string text with
          | Error _ ->
              invalid
                (Invalid_value { path; reason = "invalid signed integer" })
          | Ok value ->
              let limit = Z.shift_left Z.one (bits - 1) in
              let number = I256.to_z value in
              if
                Z.compare number (Z.neg limit) < 0
                || Z.compare number limit >= 0
              then
                invalid
                  (Invalid_value { path; reason = "signed integer overflow" });
              I256.to_be_bytes value)
      | _ -> invalid (Invalid_type name))

let hash_struct_dynamic env ~limits name json =
  let def = find_def env name in
  let fields = json_object ~path:name json in
  let type_hash = type_hash_dynamic env name in
  let data = Buffer.create 256 in
  List.iter
    (fun field ->
      let value =
        match List.assoc_opt field.dynamic_field_name fields with
        | Some value -> value
        | None ->
            invalid
              (Missing_field { type_ = name; field = field.dynamic_field_name })
      in
      Buffer.add_string data
        (encode_dynamic_value env ~limits
           ~path:(name ^ "." ^ field.dynamic_field_name)
           ~depth:0 field.dynamic_field_parsed value))
    def.dynamic_def_fields;
  keccak_bytes_hash (Hash.to_bytes type_hash ^ Buffer.contents data)

let parse_defs ~limits json =
  let entries = json_object ~path:"types" json in
  if List.length entries > limits.max_types then invalid Too_many_types;
  let names = Hashtbl.create 8 in
  let raw_defs =
    List.map
      (fun (name, fields_json) ->
        if not (is_identifier name) then invalid (Invalid_type name);
        if Hashtbl.mem names name then
          invalid (Invalid_type ("duplicate type " ^ name));
        Hashtbl.add names name ();
        let fields = json_list ~path:("types." ^ name) fields_json in
        let field_names = Hashtbl.create 8 in
        let raw_fields =
          List.map
            (fun field_json ->
              let object_ = json_object ~path:("types." ^ name) field_json in
              let field_name =
                match List.assoc_opt "name" object_ with
                | Some (`String value) -> value
                | _ ->
                    invalid
                      (Invalid_value
                         {
                           path = "types." ^ name;
                           reason = "missing field name";
                         })
              in
              let field_type =
                match List.assoc_opt "type" object_ with
                | Some (`String value) -> value
                | _ ->
                    invalid
                      (Invalid_value
                         {
                           path = "types." ^ name ^ "." ^ field_name;
                           reason = "missing field type";
                         })
              in
              if not (is_identifier field_name) then
                invalid
                  (Invalid_value
                     {
                       path = "types." ^ name;
                       reason = "invalid field name " ^ field_name;
                     });
              if Hashtbl.mem field_names field_name then
                invalid
                  (Invalid_value
                     {
                       path = "types." ^ name;
                       reason = "duplicate field " ^ field_name;
                     });
              Hashtbl.add field_names field_name ();
              (field_name, field_type))
            fields
        in
        (name, raw_fields))
      entries
  in
  if List.length raw_defs > limits.max_types then invalid Too_many_types;
  let total_fields =
    List.fold_left
      (fun total (_, fields) -> total + List.length fields)
      0 raw_defs
  in
  if total_fields > limits.max_fields then invalid Too_many_fields;
  (* First collect the names so forward references resolve, then parse types. *)
  let placeholders =
    List.map
      (fun (name, _) -> { dynamic_def_name = name; dynamic_def_fields = [] })
      raw_defs
  in
  List.map
    (fun (name, raw_fields) ->
      let fields =
        List.map
          (fun (field_name, field_type) ->
            let parsed, canonical =
              parse_type ~env:placeholders
                ~path:("types." ^ name ^ "." ^ field_name)
                ~max_array_length:limits.max_array_length field_type
            in
            {
              dynamic_field_name = field_name;
              dynamic_field_type = canonical;
              dynamic_field_parsed = parsed;
            })
          raw_fields
      in
      { dynamic_def_name = name; dynamic_def_fields = fields })
    raw_defs

let of_json ?(limits = default_limits) (json : Yojson.Safe.t) =
  if
    limits.max_bytes < 0 || limits.max_types < 0 || limits.max_fields < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Typed_data.of_json: negative limit";
  try
    let object_ = json_object ~path:"typed data" json in
    let types =
      match List.assoc_opt "types" object_ with
      | Some value -> parse_defs ~limits value
      | None -> invalid (Missing_type "types")
    in
    let primary_type =
      match List.assoc_opt "primaryType" object_ with
      | Some (`String value) -> value
      | _ ->
          invalid
            (Invalid_value
               { path = "primaryType"; reason = "missing primary type" })
    in
    let domain =
      match List.assoc_opt "domain" object_ with
      | Some value -> value
      | None ->
          invalid (Invalid_value { path = "domain"; reason = "missing domain" })
    in
    let message =
      match List.assoc_opt "message" object_ with
      | Some value -> value
      | None ->
          invalid
            (Invalid_value { path = "message"; reason = "missing message" })
    in
    let env = types in
    let _ = find_def env primary_type in
    let _ = find_def env "EIP712Domain" in
    let domain_separator =
      hash_struct_dynamic env ~limits "EIP712Domain" domain
    in
    let message_hash = hash_struct_dynamic env ~limits primary_type message in
    let digest =
      keccak_bytes_hash
        ("\x19\x01"
        ^ Hash.to_bytes domain_separator
        ^ Hash.to_bytes message_hash)
    in
    Ok
      {
        dynamic_domain_separator = domain_separator;
        dynamic_message_hash = message_hash;
        dynamic_hash = digest;
      }
  with Invalid error -> Error error

let of_string ?(limits = default_limits) text =
  if
    limits.max_bytes < 0 || limits.max_types < 0 || limits.max_fields < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Typed_data.of_string: negative limit";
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

let hash_dynamic dynamic = dynamic.dynamic_hash
let domain_separator_dynamic dynamic = dynamic.dynamic_domain_separator
let message_hash_dynamic dynamic = dynamic.dynamic_message_hash
