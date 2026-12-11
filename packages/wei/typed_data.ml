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

let ( let* ) = Result.bind
let ( let+ ) result f = Result.map f result

let map_result f list =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | value :: rest ->
        let* value = f value in
        loop (value :: acc) rest
  in
  loop [] list

let mapi_result f list =
  let rec loop index acc = function
    | [] -> Ok (List.rev acc)
    | value :: rest ->
        let* value = f ~index value in
        loop (index + 1) (value :: acc) rest
  in
  loop 0 [] list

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

let rec validate_descriptor : type a.
    string list -> string -> a Abi.ty -> (unit, error) result =
 fun visiting path ty ->
  match ty with
  | Abi.Address | Abi.Bool | Abi.String | Abi.Bytes -> Ok ()
  | Abi.Uint bits | Abi.Uint_small bits ->
      if valid_bits bits then Ok () else Error (Invalid_type path)
  | Abi.Int bits | Abi.Int_small bits ->
      if valid_bits bits then Ok () else Error (Invalid_type path)
  | Abi.Fixed_bytes length ->
      if valid_fixed_bytes length then Ok () else Error (Invalid_type path)
  | Abi.Array element -> validate_descriptor visiting path element
  | Abi.Fixed_array (count, element) ->
      if count <= 0 then Error (Invalid_type path)
      else validate_descriptor visiting path element
  | Abi.Record { record_name; record_tuple; record_fields; _ } ->
      if record_tuple || not (is_identifier record_name) then
        Error (Invalid_type record_name)
      else if List.mem record_name visiting then Error (Cyclic_type record_name)
      else validate_fields (record_name :: visiting) record_name record_fields

and validate_fields : type r k.
    string list -> string -> (r, k) Abi.fields -> (unit, error) result =
 fun visiting path fields ->
  match fields with
  | Abi.Nil -> Ok ()
  | Abi.Cons (field, rest) ->
      if not (is_identifier field.Abi.field_name) then
        Error (Invalid_type (path ^ "." ^ field.Abi.field_name))
      else
        let* () =
          validate_descriptor visiting
            (path ^ "." ^ field.Abi.field_name)
            field.Abi.field_ty
        in
        validate_fields visiting path rest

let rec field_definitions : type r k. (r, k) Abi.fields -> string list =
 fun fields ->
  match fields with
  | Abi.Nil -> []
  | Abi.Cons (field, rest) ->
      (type_of_descriptor field.Abi.field_ty ^ " " ^ field.Abi.field_name)
      :: field_definitions rest

let collect_records ty =
  match Abi.record_name ty with
  | None -> Error Not_a_struct
  | Some primary when primary = "" -> Error Not_a_struct
  | Some primary ->
      let table = Hashtbl.create 8 in
      let primary_definition = ref None in
      let rec collect : type a. a Abi.ty -> (unit, error) result = function
        | Abi.Record { record_name; record_fields; _ } ->
            let definition =
              record_name ^ "("
              ^ String.concat "," (field_definitions record_fields)
              ^ ")"
            in
            let* () =
              if String.equal record_name primary then (
                match !primary_definition with
                | Some existing when not (String.equal existing definition) ->
                    Error
                      (Invalid_type
                         ("conflicting definitions for " ^ record_name))
                | _ ->
                    primary_definition := Some definition;
                    Ok ())
              else
                match Hashtbl.find_opt table record_name with
                | Some existing when not (String.equal existing definition) ->
                    Error
                      (Invalid_type
                         ("conflicting definitions for " ^ record_name))
                | Some _ -> Ok ()
                | None ->
                    Hashtbl.add table record_name definition;
                    Ok ()
            in
            iter_fields record_fields
        | Abi.Array element -> collect element
        | Abi.Fixed_array (_, element) -> collect element
        | _ -> Ok ()
      and iter_fields : type r k. (r, k) Abi.fields -> (unit, error) result =
       fun fields ->
        match fields with
        | Abi.Nil -> Ok ()
        | Abi.Cons (field, rest) ->
            let* () = collect field.Abi.field_ty in
            iter_fields rest
      in
      let* () = collect ty in
      let* definition =
        match !primary_definition with
        | Some definition -> Ok definition
        | None -> Error Not_a_struct
      in
      Ok (definition, table)

let encode_type ty =
  let* primary_definition, table = collect_records ty in
  let dependencies =
    Hashtbl.to_seq_keys table |> List.of_seq |> List.sort String.compare
  in
  Ok
    (String.concat ""
       (primary_definition
       :: List.map (fun name -> Hashtbl.find table name) dependencies))

let type_hash ty =
  let+ encoded = encode_type ty in
  Keccak.hash encoded

let rec encode_value : type a.
    (string, Hash.t) Hashtbl.t -> int -> a Abi.ty -> a -> (string, error) result
    =
 fun type_hashes depth ty value ->
  match ty with
  | Abi.Address -> Ok (zeros 12 ^ Address.to_bytes value)
  | Abi.Bool -> Ok (word_of_bool value)
  | Abi.Uint bits ->
      let limit = Z.shift_left Z.one bits in
      let number = U256.to_z value in
      if Z.compare number limit >= 0 then
        Error (Invalid_value { path = "value"; reason = "uint overflow" })
      else Ok (U256.to_be_bytes value)
  | Abi.Uint_small bits ->
      let limit = Z.shift_left Z.one bits in
      let number = Z.of_int value in
      if Z.sign number < 0 || Z.compare number limit >= 0 then
        Error (Invalid_value { path = "value"; reason = "uint overflow" })
      else Ok (U256.to_be_bytes (Internal.ok (U256.of_z number)))
  | Abi.Int bits ->
      let limit = Z.shift_left Z.one (bits - 1) in
      let number = I256.to_z value in
      if Z.compare number (Z.neg limit) < 0 || Z.compare number limit >= 0 then
        Error (Invalid_value { path = "value"; reason = "int overflow" })
      else Ok (I256.to_be_bytes value)
  | Abi.Int_small bits ->
      let limit = Z.shift_left Z.one (bits - 1) in
      let number = Z.of_int value in
      if Z.compare number (Z.neg limit) < 0 || Z.compare number limit >= 0 then
        Error (Invalid_value { path = "value"; reason = "int overflow" })
      else Ok (I256.to_be_bytes (Internal.ok (I256.of_z number)))
  | Abi.Fixed_bytes length ->
      if String.length value <> length then
        Error
          (Invalid_value
             { path = "value"; reason = "fixed bytes length mismatch" })
      else Ok (value ^ zeros (32 - length))
  | Abi.String -> Ok (keccak_bytes value)
  | Abi.Bytes -> Ok (keccak_bytes value)
  | Abi.Array element ->
      if depth > 32 then Error Too_deep
      else
        let+ values =
          map_result (encode_value type_hashes (depth + 1) element) value
        in
        keccak_bytes (String.concat "" values)
  | Abi.Fixed_array (count, element) ->
      if List.length value <> count then
        Error
          (Invalid_value
             { path = "value"; reason = "fixed array length mismatch" })
      else if depth > 32 then Error Too_deep
      else
        let+ values =
          map_result (encode_value type_hashes (depth + 1) element) value
        in
        keccak_bytes (String.concat "" values)
  | Abi.Record _ ->
      if depth > 32 then Error Too_deep
      else encode_struct type_hashes (depth + 1) ty value

and encode_struct : type a.
    (string, Hash.t) Hashtbl.t -> int -> a Abi.ty -> a -> (string, error) result
    =
 fun type_hashes depth ty value ->
  match ty with
  | Abi.Record { record_name; record_fields; _ } ->
      let* type_hash =
        match Hashtbl.find_opt type_hashes record_name with
        | Some type_hash -> Ok type_hash
        | None ->
            let+ type_hash = type_hash ty in
            Hashtbl.replace type_hashes record_name type_hash;
            type_hash
      in
      let+ data = encode_fields type_hashes (depth + 1) record_fields value in
      keccak_bytes (Hash.to_bytes type_hash ^ data)
  | _ -> Error Not_a_struct

and encode_fields : type r k.
    (string, Hash.t) Hashtbl.t ->
    int ->
    (r, k) Abi.fields ->
    r ->
    (string, error) result =
 fun type_hashes depth fields value ->
  match fields with
  | Abi.Nil -> Ok ""
  | Abi.Cons (field, rest) ->
      let* head =
        encode_value type_hashes depth field.Abi.field_ty
          (field.Abi.field_get value)
      in
      let+ tail = encode_fields type_hashes depth rest value in
      head ^ tail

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
  let type_hashes = Hashtbl.create 8 in
  let+ encoded = encode_struct type_hashes 0 descriptor.descriptor value in
  Internal.ok (Hash.of_bytes encoded)

let hash domain descriptor value =
  let* message_hash = hash_struct descriptor value in
  Ok
    (keccak_bytes_hash
       ("\x19\x01"
       ^ Hash.to_bytes (domain_separator domain)
       ^ Hash.to_bytes message_hash))

let of_abi descriptor =
  match Abi.record_name descriptor with
  | None -> Error Not_a_struct
  | Some name when name = "" -> Error Not_a_struct
  | Some _ ->
      let+ () = validate_descriptor [] "record" descriptor in
      { descriptor }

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

let invalid_value ~path reason =
  Error (Invalid_value { path = Lazy.force path; reason })

let json_string ~path = function
  | `String value -> Ok value
  | _ -> invalid_value ~path "expected a string"

let json_list ~path = function
  | `List values -> Ok values
  | _ -> invalid_value ~path "expected an array"

let json_object ~path = function
  | `Assoc fields -> Ok fields
  | _ -> invalid_value ~path "expected an object"

module String_map = Map.Make (String)

type base_type = Builtin of string | Custom of int
type parsed_type = { base : base_type; dimensions : int option list }

type dynamic_field = {
  dynamic_field_name : string;
  dynamic_field_type : string;
  dynamic_field_parsed : parsed_type;
}

type dynamic_def = {
  dynamic_def_name : string;
  dynamic_def_fields : dynamic_field list;
  dynamic_def_field_indices : int String_map.t;
}

let canonical_base base dimensions =
  base
  ^ String.concat ""
      (List.rev_map
         (function
           | None -> "[]" | Some count -> "[" ^ string_of_int count ^ "]")
         dimensions)

(* Dimensions are stored outermost first, which is the order the encoder
   consumes them; the reversed list is computed once here rather than once per
   array element. *)
let parse_dimensions ~path ~max_array_length ~max_depth text =
  let length = String.length text in
  let rec loop position count dimensions =
    if position < 0 || text.[position] <> ']' then
      Ok (String.sub text 0 (position + 1), List.rev dimensions)
    else if count >= max_depth then Error Too_deep
    else
      match String.rindex_from_opt text (position - 1) '[' with
      | None -> invalid_value ~path "array suffix is malformed"
      | Some start ->
          let inside = String.sub text (start + 1) (position - start - 1) in
          let* dimension =
            if inside = "" then Ok None
            else if
              (String.length inside > 1 && inside.[0] = '0')
              || not
                   (String.for_all
                      (function '0' .. '9' -> true | _ -> false)
                      inside)
            then invalid_value ~path "fixed array length is malformed"
            else
              match int_of_string_opt inside with
              | Some count when count > 0 && count <= max_array_length ->
                  Ok (Some count)
              | _ -> invalid_value ~path "fixed array length is out of range"
          in
          loop (start - 1) (count + 1) (dimension :: dimensions)
  in
  if length = 0 then invalid_value ~path "empty type"
  else loop (length - 1) 0 []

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
    if digits_only digits && String.length digits <= 2 && digits.[0] <> '0' then
      let length = int_of_string digits in
      if valid_fixed_bytes length then Some base else None
    else None
  else if starts_with "uint" base then
    let digits = String.sub base 4 (String.length base - 4) in
    if
      digits_only digits
      && String.length digits <= 3
      && digits.[0] <> '0'
      && valid_bits (int_of_string digits)
    then Some base
    else None
  else if starts_with "int" base then
    let digits = String.sub base 3 (String.length base - 3) in
    if
      digits_only digits
      && String.length digits <= 3
      && digits.[0] <> '0'
      && valid_bits (int_of_string digits)
    then Some base
    else None
  else None

let find_def_index names name =
  match String_map.find_opt name names with
  | Some index -> Ok index
  | None -> Error (Unknown_type name)

let parse_type ~names ~path ~max_array_length ~max_depth text =
  let* base_text, dimensions =
    parse_dimensions ~path ~max_array_length ~max_depth text
  in
  let* base =
    match builtin base_text with
    | Some canonical -> Ok (Builtin canonical)
    | None -> (
        match String_map.find_opt base_text names with
        | Some index -> Ok (Custom index)
        | None ->
            if
              starts_with "uint" base_text
              || starts_with "int" base_text
              || starts_with "bytes" base_text
            then Error (Invalid_type base_text)
            else if not (is_identifier base_text) then
              Error (Invalid_type base_text)
            else Error (Unknown_type base_text))
  in
  let canonical =
    match base with
    | Builtin name -> canonical_base name dimensions
    | Custom _ -> canonical_base base_text dimensions
  in
  Ok ({ base; dimensions }, canonical)

let definition def =
  def.dynamic_def_name ^ "("
  ^ String.concat ","
      (List.map
         (fun field ->
           field.dynamic_field_type ^ " " ^ field.dynamic_field_name)
         def.dynamic_def_fields)
  ^ ")"

type visit = Unseen | Visiting | Done

let build_type_hashes defs =
  let dependencies =
    Array.map
      (fun def ->
        List.filter_map
          (fun field ->
            match field.dynamic_field_parsed.base with
            | Builtin _ -> None
            | Custom index -> Some index)
          def.dynamic_def_fields)
      defs
  in
  let count = Array.length defs in
  (* Validate all declarations, including those unused by the message. The
     explicit stack keeps graph traversal independent of the OCaml stack. *)
  let visits = Array.make count Unseen in
  let rec visit index pending =
    match visits.(index) with
    | Done -> resume pending
    | Visiting -> Error (Cyclic_type defs.(index).dynamic_def_name)
    | Unseen ->
        visits.(index) <- Visiting;
        resume ((index, dependencies.(index)) :: pending)
  and resume = function
    | [] -> Ok ()
    | (index, []) :: pending ->
        visits.(index) <- Done;
        resume pending
    | (index, child :: rest) :: pending -> visit child ((index, rest) :: pending)
  in
  let rec validate index =
    if index = count then Ok ()
    else
      let* () = visit index [] in
      validate (index + 1)
  in
  let* () = validate 0 in
  let definitions = Array.map definition defs in
  let order = Array.init count Fun.id in
  Array.sort
    (fun left right ->
      String.compare defs.(left).dynamic_def_name defs.(right).dynamic_def_name)
    order;
  let ranks = Array.make count 0 in
  Array.iteri (fun rank index -> ranks.(index) <- rank) order;
  let seen_from = Array.make count (-1) in
  let hash root =
    seen_from.(root) <- root;
    let rec collect found = function
      | [] -> found
      | [] :: pending -> collect found pending
      | (index :: rest) :: pending ->
          if seen_from.(index) = root then collect found (rest :: pending)
          else (
            seen_from.(index) <- root;
            collect (index :: found) (dependencies.(index) :: rest :: pending))
    in
    let reachable = collect [] [ dependencies.(root) ] in
    let sorted =
      List.sort
        (fun left right -> Int.compare ranks.(left) ranks.(right))
        reachable
    in
    Digestif.KECCAK_256.(
      List.fold_left
        (fun ctx index -> feed_string ctx definitions.(index))
        (feed_string empty definitions.(root))
        sorted
      |> get |> to_raw_string)
    |> Hash.of_bytes |> Internal.ok
  in
  Ok (Array.init count (fun index -> lazy (hash index)))

let integer_text ~path = function
  | `Int value -> Ok (string_of_int value)
  | `Intlit value -> Ok value
  | `String value -> Ok value
  | _ -> invalid_value ~path "expected an integer"

let rec encode_dynamic_value env ~type_hashes ~limits ~path ~depth parsed json =
  match parsed.dimensions with
  | [] ->
      encode_dynamic_base env ~type_hashes ~limits ~path ~depth parsed.base json
  | dimension :: rest ->
      if depth >= limits.max_depth then Error Too_deep
      else
        let* values = json_list ~path json in
        let* () =
          match dimension with
          | Some count when List.length values <> count ->
              invalid_value ~path "fixed array length does not match the type"
          | Some _ -> Ok ()
          | None ->
              if List.length values > limits.max_array_length then
                Error Too_many_values
              else Ok ()
        in
        let element = { parsed with dimensions = rest } in
        let* encoded =
          mapi_result
            (fun ~index value ->
              encode_dynamic_value env ~type_hashes ~limits
                ~path:(lazy (Printf.sprintf "%s[%d]" (Lazy.force path) index))
                ~depth:(depth + 1) element value)
            values
        in
        Ok (keccak_bytes (String.concat "" encoded))

and encode_dynamic_base env ~type_hashes ~limits ~path ~depth base json =
  match base with
  | Custom index ->
      if depth >= limits.max_depth then Error Too_deep
      else
        let+ hash =
          hash_struct_dynamic env ~type_hashes ~limits ~path ~depth:(depth + 1)
            index json
        in
        Hash.to_bytes hash
  | Builtin name -> (
      match name with
      | "address" ->
          let* text = json_string ~path json in
          let* address =
            match Address.of_string text with
            | Ok address -> Ok address
            | Error _ -> invalid_value ~path "invalid address"
          in
          Ok (zeros 12 ^ Address.to_bytes address)
      | "bool" -> (
          match json with
          | `Bool value -> Ok (word_of_bool value)
          | _ -> invalid_value ~path "expected a boolean")
      | "string" ->
          let+ text = json_string ~path json in
          keccak_bytes text
      | "bytes" -> (
          let* text = json_string ~path json in
          match Hex.decode text with
          | Ok bytes -> Ok (keccak_bytes bytes)
          | Error _ -> invalid_value ~path "invalid bytes")
      | _ when String.length name > 5 && String.sub name 0 5 = "bytes" -> (
          let length =
            int_of_string (String.sub name 5 (String.length name - 5))
          in
          let* text = json_string ~path json in
          match Hex.decode text with
          | Ok bytes when String.length bytes = length ->
              Ok (bytes ^ zeros (32 - length))
          | Ok _ ->
              invalid_value ~path "fixed bytes length does not match the type"
          | Error _ -> invalid_value ~path "invalid fixed bytes")
      | _ when String.length name > 4 && String.sub name 0 4 = "uint" -> (
          let bits =
            int_of_string (String.sub name 4 (String.length name - 4))
          in
          let* text = integer_text ~path json in
          match U256.of_string text with
          | Error _ -> invalid_value ~path "invalid unsigned integer"
          | Ok value ->
              let limit = Z.shift_left Z.one bits in
              if Z.compare (U256.to_z value) limit >= 0 then
                invalid_value ~path "unsigned integer overflow"
              else Ok (U256.to_be_bytes value))
      | _ when String.length name > 3 && String.sub name 0 3 = "int" -> (
          let bits =
            int_of_string (String.sub name 3 (String.length name - 3))
          in
          let* text = integer_text ~path json in
          match I256.of_string text with
          | Error _ -> invalid_value ~path "invalid signed integer"
          | Ok value ->
              let limit = Z.shift_left Z.one (bits - 1) in
              let number = I256.to_z value in
              if
                Z.compare number (Z.neg limit) < 0
                || Z.compare number limit >= 0
              then invalid_value ~path "signed integer overflow"
              else Ok (I256.to_be_bytes value))
      | _ -> Error (Invalid_type name))

and hash_struct_dynamic env ~type_hashes ~limits ~path ~depth index json =
  let def = env.(index) in
  let* fields = json_object ~path json in
  let values = Array.make (List.length def.dynamic_def_fields) None in
  List.iter
    (fun (name, value) ->
      match String_map.find_opt name def.dynamic_def_field_indices with
      | Some index when Option.is_none values.(index) ->
          values.(index) <- Some value
      | _ -> ())
    fields;
  let* parts =
    mapi_result
      (fun ~index field ->
        let name = field.dynamic_field_name in
        let* value =
          match values.(index) with
          | Some value -> Ok value
          | None ->
              Error
                (Missing_field { type_ = def.dynamic_def_name; field = name })
        in
        encode_dynamic_value env ~type_hashes ~limits
          ~path:(lazy (Lazy.force path ^ "." ^ name))
          ~depth field.dynamic_field_parsed value)
      def.dynamic_def_fields
  in
  let type_hash = Lazy.force type_hashes.(index) in
  Ok (keccak_bytes_hash (Hash.to_bytes type_hash ^ String.concat "" parts))

let parse_defs ~limits json =
  let* entries = json_object ~path:(lazy "types") json in
  if List.length entries > limits.max_types then Error Too_many_types
  else
    let names = ref String_map.empty in
    let field_count = ref 0 in
    let* raw_defs =
      mapi_result
        (fun ~index (name, fields_json) ->
          if not (is_identifier name) then Error (Invalid_type name)
          else if String_map.mem name !names then
            Error (Invalid_type ("duplicate type " ^ name))
          else (
            names := String_map.add name index !names;
            let* fields =
              json_list ~path:(lazy ("types." ^ name)) fields_json
            in
            let count = List.length fields in
            let* () =
              if count > limits.max_fields - !field_count then
                Error Too_many_fields
              else (
                field_count := !field_count + count;
                Ok ())
            in
            let field_names = ref String_map.empty in
            let+ raw_fields =
              mapi_result
                (fun ~index field_json ->
                  let* object_ =
                    json_object ~path:(lazy ("types." ^ name)) field_json
                  in
                  let* field_name =
                    match List.assoc_opt "name" object_ with
                    | Some (`String value) -> Ok value
                    | _ ->
                        Error
                          (Invalid_value
                             {
                               path = "types." ^ name;
                               reason = "missing field name";
                             })
                  in
                  let* field_type =
                    match List.assoc_opt "type" object_ with
                    | Some (`String value) -> Ok value
                    | _ ->
                        Error
                          (Invalid_value
                             {
                               path = "types." ^ name ^ "." ^ field_name;
                               reason = "missing field type";
                             })
                  in
                  if not (is_identifier field_name) then
                    Error
                      (Invalid_value
                         {
                           path = "types." ^ name;
                           reason = "invalid field name " ^ field_name;
                         })
                  else if String_map.mem field_name !field_names then
                    Error
                      (Invalid_value
                         {
                           path = "types." ^ name;
                           reason = "duplicate field " ^ field_name;
                         })
                  else (
                    field_names := String_map.add field_name index !field_names;
                    Ok (field_name, field_type)))
                fields
            in
            (name, !field_names, raw_fields)))
        entries
    in
    let+ defs =
      map_result
        (fun (name, field_indices, raw_fields) ->
          let+ fields =
            map_result
              (fun (field_name, field_type) ->
                let+ parsed, canonical =
                  parse_type ~names:!names
                    ~path:(lazy ("types." ^ name ^ "." ^ field_name))
                    ~max_array_length:limits.max_array_length
                    ~max_depth:limits.max_depth field_type
                in
                {
                  dynamic_field_name = field_name;
                  dynamic_field_type = canonical;
                  dynamic_field_parsed = parsed;
                })
              raw_fields
          in
          {
            dynamic_def_name = name;
            dynamic_def_fields = fields;
            dynamic_def_field_indices = field_indices;
          })
        raw_defs
    in
    (!names, Array.of_list defs)

let of_json ?(limits = default_limits) (json : Yojson.Safe.t) =
  if
    limits.max_bytes < 0 || limits.max_types < 0 || limits.max_fields < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Typed_data.of_json: negative limit";
  let* object_ = json_object ~path:(lazy "typed data") json in
  let* names, defs =
    match List.assoc_opt "types" object_ with
    | Some value -> parse_defs ~limits value
    | None -> Error (Missing_type "types")
  in
  let* primary_type =
    match List.assoc_opt "primaryType" object_ with
    | Some (`String value) -> Ok value
    | _ ->
        Error
          (Invalid_value
             { path = "primaryType"; reason = "missing primary type" })
  in
  let* domain =
    match List.assoc_opt "domain" object_ with
    | Some value -> Ok value
    | None ->
        Error (Invalid_value { path = "domain"; reason = "missing domain" })
  in
  let* message =
    match List.assoc_opt "message" object_ with
    | Some value -> Ok value
    | None ->
        Error (Invalid_value { path = "message"; reason = "missing message" })
  in
  let* primary = find_def_index names primary_type in
  let* domain_index = find_def_index names "EIP712Domain" in
  let* type_hashes = build_type_hashes defs in
  let* domain_separator =
    hash_struct_dynamic defs ~type_hashes ~limits
      ~path:(lazy "EIP712Domain")
      ~depth:0 domain_index domain
  in
  let* message_hash =
    hash_struct_dynamic defs ~type_hashes ~limits
      ~path:(lazy primary_type)
      ~depth:0 primary message
  in
  let digest =
    keccak_bytes_hash
      ("\x19\x01" ^ Hash.to_bytes domain_separator ^ Hash.to_bytes message_hash)
  in
  Ok
    {
      dynamic_domain_separator = domain_separator;
      dynamic_message_hash = message_hash;
      dynamic_hash = digest;
    }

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

let equal_domain (left : domain) (right : domain) =
  Option.equal String.equal left.name right.name
  && Option.equal String.equal left.version right.version
  && Option.equal U256.equal left.chain_id right.chain_id
  && Option.equal Address.equal left.verifying_contract right.verifying_contract
  && Option.equal Hash.equal left.salt right.salt

let equal_dynamic (left : dynamic) (right : dynamic) =
  Hash.equal left.dynamic_domain_separator right.dynamic_domain_separator
  && Hash.equal left.dynamic_message_hash right.dynamic_message_hash
  && Hash.equal left.dynamic_hash right.dynamic_hash

let pp_domain ppf (domain : domain) =
  Format.fprintf ppf
    "domain(name=%a version=%a chainId=%a verifyingContract=%a salt=%a)"
    (Format.pp_print_option Format.pp_print_string)
    domain.name
    (Format.pp_print_option Format.pp_print_string)
    domain.version
    (Format.pp_print_option U256.pp)
    domain.chain_id
    (Format.pp_print_option Address.pp)
    domain.verifying_contract
    (Format.pp_print_option Hash.pp)
    domain.salt

let pp_dynamic ppf (dynamic : dynamic) =
  Format.fprintf ppf "domain=%a message=%a digest=%a" Hash.pp
    dynamic.dynamic_domain_separator Hash.pp dynamic.dynamic_message_hash
    Hash.pp dynamic.dynamic_hash

let hash_dynamic dynamic = dynamic.dynamic_hash
let domain_separator_dynamic dynamic = dynamic.dynamic_domain_separator
let message_hash_dynamic dynamic = dynamic.dynamic_message_hash
