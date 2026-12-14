(* Typed ABI witnesses and the head/tail codec.

   One witness drives encoding, decoding, the canonical type string, and the
   function selector. Decoding is strict: offsets must be canonical, padding
   must be zero, integers must fit their declared width, and the input must be
   consumed exactly. *)

let ( let* ) = Result.bind
let ( let+ ) result f = Result.map f result

let rec map_result f = function
  | [] -> Ok []
  | value :: rest ->
      let* value = f value in
      let* rest = map_result f rest in
      Ok (value :: rest)

type _ ty =
  | Address : Address.t ty
  | Bool : bool ty
  | Uint : int -> U256.t ty
  | Int : int -> I256.t ty
  | Uint_small : int -> int ty
  | Int_small : int -> int ty
  | Fixed_bytes : int -> string ty
  | String : string ty
  | Bytes : string ty
  | Array : 'a ty -> 'a list ty
  | Fixed_array : int * 'a ty -> 'a list ty
  | Record : {
      record_name : string;
      record_tuple : bool;
      record_fields : ('r, 'k) fields;
      record_make : 'k;
    }
      -> 'r ty

and ('r, 'a) field = {
  field_name : string;
  field_ty : 'a ty;
  field_get : 'r -> 'a;
}

and ('r, 'k) fields =
  | Nil : ('r, 'r) fields
  | Cons : ('r, 'a) field * ('r, 'k) fields -> ('r, 'a -> 'k) fields

let uint256 = Uint 256
let int256 = Int 256
let address = Address
let bool = Bool
let bytes = Bytes
let string = String
let field name ty get = { field_name = name; field_ty = ty; field_get = get }

let record name fields make =
  Record
    {
      record_name = name;
      record_tuple = false;
      record_fields = fields;
      record_make = make;
    }

let tuple name fields make =
  Record
    {
      record_name = name;
      record_tuple = true;
      record_fields = fields;
      record_make = make;
    }

let tuple2 first second =
  tuple ""
    (Cons (field "" first fst, Cons (field "" second snd, Nil)))
    (fun first second -> (first, second))

let tuple3 first second third =
  tuple ""
    (Cons
       ( field "" first (fun (first, _, _) -> first),
         Cons
           ( field "" second (fun (_, second, _) -> second),
             Cons (field "" third (fun (_, _, third) -> third), Nil) ) ))
    (fun first second third -> (first, second, third))

let tuple4 first second third fourth =
  tuple ""
    (Cons
       ( field "" first (fun (first, _, _, _) -> first),
         Cons
           ( field "" second (fun (_, second, _, _) -> second),
             Cons
               ( field "" third (fun (_, _, third, _) -> third),
                 Cons (field "" fourth (fun (_, _, _, fourth) -> fourth), Nil)
               ) ) ))
    (fun first second third fourth -> (first, second, third, fourth))

type error =
  | Invalid_bits of int
  | Invalid_fixed_bytes of int
  | Invalid_bool
  | Integer_out_of_range of { bits : int; value : string }
  | Wrong_fixed_bytes_length of { expected : int; actual : int }
  | Wrong_array_length of { expected : int; actual : int }
  | Unexpected_end of int
  | Invalid_offset of int
  | Non_canonical_offset of int
  | Non_canonical_padding of int
  | Too_deep
  | Too_many_items
  | Too_large
  | Trailing_bytes of int

let pp_error ppf = function
  | Invalid_bits bits -> Format.fprintf ppf "invalid ABI integer width %d" bits
  | Invalid_fixed_bytes length ->
      Format.fprintf ppf "invalid fixed bytes width %d" length
  | Invalid_bool -> Format.pp_print_string ppf "ABI bool is not 0 or 1"
  | Integer_out_of_range { bits; value } ->
      Format.fprintf ppf "%s does not fit in %d bits" value bits
  | Wrong_fixed_bytes_length { expected; actual } ->
      Format.fprintf ppf "expected %d fixed bytes, got %d" expected actual
  | Wrong_array_length { expected; actual } ->
      Format.fprintf ppf "expected %d array elements, got %d" expected actual
  | Unexpected_end offset ->
      Format.fprintf ppf "unexpected end of ABI data at offset %d" offset
  | Invalid_offset offset ->
      Format.fprintf ppf "invalid ABI offset at byte %d" offset
  | Non_canonical_offset offset ->
      Format.fprintf ppf "non-canonical ABI offset at byte %d" offset
  | Non_canonical_padding offset ->
      Format.fprintf ppf "non-zero ABI padding at byte %d" offset
  | Too_deep -> Format.pp_print_string ppf "ABI nesting is too deep"
  | Too_many_items -> Format.pp_print_string ppf "ABI value has too many items"
  | Too_large -> Format.pp_print_string ppf "ABI input is too large"
  | Trailing_bytes count ->
      Format.fprintf ppf "%d trailing byte(s) after the ABI value" count

let valid_bits bits = bits >= 8 && bits <= 256 && bits mod 8 = 0
let valid_small_bits bits = bits >= 8 && bits <= 48 && bits mod 8 = 0
let word_size = 32

let check_bits = function
  | bits when valid_bits bits -> Ok bits
  | bits -> Error (Invalid_bits bits)

let check_small_bits = function
  | bits when valid_small_bits bits -> Ok bits
  | bits -> Error (Invalid_bits bits)

let check_fixed_bytes = function
  | length when length >= 1 && length <= 32 -> Ok length
  | length -> Error (Invalid_fixed_bytes length)

let rec validate_witness : type a. a ty -> (unit, error) result = function
  | Address | Bool | String | Bytes -> Ok ()
  | Uint bits | Int bits -> (
      match check_bits bits with Ok _ -> Ok () | Error error -> Error error)
  | Uint_small bits | Int_small bits -> (
      match check_small_bits bits with
      | Ok _ -> Ok ()
      | Error error -> Error error)
  | Fixed_bytes length -> (
      match check_fixed_bytes length with
      | Ok _ -> Ok ()
      | Error error -> Error error)
  | Array element -> validate_witness element
  | Fixed_array (count, element) ->
      if count < 0 then Error Too_many_items else validate_witness element
  | Record { record_fields; _ } -> validate_witness_fields record_fields

and validate_witness_fields : type r k. (r, k) fields -> (unit, error) result =
  function
  | Nil -> Ok ()
  | Cons (field, rest) ->
      let* () = validate_witness field.field_ty in
      validate_witness_fields rest

let rec is_dynamic : type a. a ty -> bool = function
  | Address | Bool | Uint _ | Int _ | Uint_small _ | Int_small _ | Fixed_bytes _
    ->
      false
  | String | Bytes | Array _ -> true
  | Fixed_array (_, element) -> is_dynamic element
  | Record { record_fields; _ } -> fields_dynamic record_fields

and fields_dynamic : type r k. (r, k) fields -> bool = function
  | Nil -> false
  | Cons (field, rest) -> is_dynamic field.field_ty || fields_dynamic rest

let rec static_size : type a. a ty -> int = function
  | Address | Bool | Uint _ | Int _ | Uint_small _ | Int_small _ | Fixed_bytes _
    ->
      word_size
  | String | Bytes | Array _ -> invalid_arg "Abi.static_size: dynamic type"
  | Fixed_array (count, element) -> count * static_size element
  | Record { record_fields; _ } -> fields_static_size record_fields

and fields_static_size : type r k. (r, k) fields -> int = function
  | Nil -> 0
  | Cons (field, rest) -> static_size field.field_ty + fields_static_size rest

let rec head_size : type a. a ty -> int = function
  | element when is_dynamic element -> word_size
  | element -> static_size element

and head_size_fields : type r k. (r, k) fields -> int = function
  | Nil -> 0
  | Cons (field, rest) -> head_size field.field_ty + head_size_fields rest

let rec type_string : type a. a ty -> string = function
  | Address -> "address"
  | Bool -> "bool"
  | Uint bits -> "uint" ^ string_of_int bits
  | Int bits -> "int" ^ string_of_int bits
  | Uint_small bits -> "uint" ^ string_of_int bits
  | Int_small bits -> "int" ^ string_of_int bits
  | Fixed_bytes length -> "bytes" ^ string_of_int length
  | String -> "string"
  | Bytes -> "bytes"
  | Array element -> type_string element ^ "[]"
  | Fixed_array (count, element) ->
      type_string element ^ "[" ^ string_of_int count ^ "]"
  | Record { record_fields; _ } -> "(" ^ field_types record_fields ^ ")"

and field_types : type r k. (r, k) fields -> string = function
  | Nil -> ""
  | Cons (field, Nil) -> type_string field.field_ty
  | Cons (field, rest) -> type_string field.field_ty ^ "," ^ field_types rest

let pp_ty ppf ty = Format.pp_print_string ppf (type_string ty)

let record_name : type a. a ty -> string option = function
  | Record { record_name; record_tuple = false; _ } -> Some record_name
  | _ -> None

let is_tuple : type a. a ty -> bool = function
  | Record { record_tuple = true; _ } -> true
  | _ -> false

(* Function signatures and selectors. *)

type ('k, 'r) params =
  | [] : ('r, 'r) params
  | ( :: ) : 'a ty * ('k, 'r) params -> ('a -> 'k, 'r) params

let rec param_types : type k r. (k, r) params -> string = function
  | [] -> ""
  | [ ty ] -> type_string ty
  | ty :: rest -> type_string ty ^ "," ^ param_types rest

let signature name params = name ^ "(" ^ param_types params ^ ")"

let selector name params =
  String.sub (Hash.to_bytes (Keccak.hash (signature name params))) 0 4

let selector_hex name params = Hex.encode (selector name params)

(* Head/tail encoding. A slot is either a complete static head or the tail
   bytes of a dynamic value, whose head becomes an offset. *)

type slot = Static of string | Dynamic of string

let zeros count = String.make count '\000'
let padded_length length = (length + word_size - 1) / word_size * word_size

let encode_slots slots =
  let head_length =
    List.fold_left
      (fun total -> function
        | Static head -> total + String.length head
        | Dynamic _ -> total + word_size)
      0 slots
  in
  let heads = Buffer.create head_length in
  let tails = Buffer.create 128 in
  let offset = ref head_length in
  List.iter
    (function
      | Static head -> Buffer.add_string heads head
      | Dynamic tail ->
          Buffer.add_string heads
            (U256.to_be_bytes (Internal.ok (U256.of_int !offset)));
          Buffer.add_string tails tail;
          offset := !offset + String.length tail)
    slots;
  Buffer.contents heads ^ Buffer.contents tails

let encode_string_tail value =
  let length = String.length value in
  U256.to_be_bytes (Internal.ok (U256.of_int length))
  ^ value
  ^ zeros (padded_length length - length)

let encode_uint bits value =
  let* bits = check_bits bits in
  let limit = Z.shift_left Z.one bits in
  if Z.sign value < 0 || Z.compare value limit >= 0 then
    Error (Integer_out_of_range { bits; value = Z.to_string value })
  else Ok (Static (U256.to_be_bytes (Internal.ok (U256.of_z value))))

let encode_int bits value =
  let* bits = check_bits bits in
  let limit = Z.shift_left Z.one (bits - 1) in
  if Z.compare value (Z.neg limit) < 0 || Z.compare value limit >= 0 then
    Error (Integer_out_of_range { bits; value = Z.to_string value })
  else Ok (Static (I256.to_be_bytes (Internal.ok (I256.of_z value))))

let rec encode_slots_of_fields : type r k.
    (r, k) fields -> r -> (slot list, error) result =
 fun fields record ->
  match fields with
  | Nil -> Ok []
  | Cons (field, rest) ->
      let* slot = encode_slot field.field_ty (field.field_get record) in
      let* slots = encode_slots_of_fields rest record in
      Ok (List.cons slot slots)

and encode_slot : type a. a ty -> a -> (slot, error) result =
 fun ty value ->
  match ty with
  | Address -> Ok (Static (zeros 12 ^ Address.to_bytes value))
  | Bool ->
      Ok (Static (U256.to_be_bytes (if value then U256.one else U256.zero)))
  | Uint bits -> encode_uint bits (U256.to_z value)
  | Int bits -> encode_int bits (I256.to_z value)
  | Uint_small bits -> encode_uint bits (Z.of_int value)
  | Int_small bits -> encode_int bits (Z.of_int value)
  | Fixed_bytes length ->
      let* length = check_fixed_bytes length in
      if String.length value <> length then
        Error
          (Wrong_fixed_bytes_length
             { expected = length; actual = String.length value })
      else Ok (Static (value ^ zeros (word_size - length)))
  | String -> Ok (Dynamic (encode_string_tail value))
  | Bytes -> Ok (Dynamic (encode_string_tail value))
  | Array element ->
      let* slots = map_result (encode_slot element) value in
      Ok
        (Dynamic
           (U256.to_be_bytes (Internal.ok (U256.of_int (List.length value)))
           ^ encode_slots slots))
  | Fixed_array (count, element) ->
      if List.length value <> count then
        Error
          (Wrong_array_length { expected = count; actual = List.length value })
      else
        let* slots = map_result (encode_slot element) value in
        if is_dynamic element then Ok (Dynamic (encode_slots slots))
        else Ok (Static (encode_slots slots))
  | Record { record_fields; _ } ->
      let* slots = encode_slots_of_fields record_fields value in
      if is_dynamic ty then Ok (Dynamic (encode_slots slots))
      else Ok (Static (encode_slots slots))

let encode ty value =
  match validate_witness ty with
  | Error _ as error -> error
  | Ok () ->
      let+ slot = encode_slot ty value in
      encode_slots [ slot ]

let rec encode_params : type k.
    string ->
    (k, (string, error) result) params ->
    slot list ->
    error option ->
    k =
 fun prefix params slots error ->
  match params with
  | [] -> (
      match error with
      | Some error -> Error error
      | None -> Ok (prefix ^ encode_slots (List.rev slots)))
  | ty :: rest ->
      fun value ->
        let slots, error =
          match error with
          | Some _ -> (slots, error)
          | None -> (
              match validate_witness ty with
              | Error item_error -> (slots, Some item_error)
              | Ok () -> (
                  match encode_slot ty value with
                  | Ok slot -> (List.cons slot slots, None)
                  | Error item_error -> (slots, Some item_error)))
        in
        encode_params prefix rest slots error

let encode_call ~selector params = encode_params selector params [] None
let encode_args params = encode_call ~selector:"" params

(* Decoding. *)

let word data ~offset ~limit =
  if offset < 0 || offset > limit - word_size then Error (Unexpected_end offset)
  else Ok (String.sub data offset word_size)

let zero_padding data ~offset ~length =
  let rec loop index =
    if index = offset + length then Ok ()
    else if index < 0 || index >= String.length data then
      Error (Unexpected_end index)
    else if data.[index] <> '\000' then Error (Non_canonical_padding index)
    else loop (index + 1)
  in
  loop offset

let offset_of_word data ~offset ~limit =
  match word data ~offset ~limit with
  | Error _ as error -> error
  | Ok bytes -> (
      match U256.of_be_bytes bytes with
      | Error _ -> Error (Invalid_offset offset)
      | Ok number -> (
          match U256.to_int number with
          | None -> Error (Invalid_offset offset)
          | Some value when value < 0 || value mod word_size <> 0 ->
              Error (Invalid_offset offset)
          | Some value -> Ok value))

let u256_of_word bytes = Internal.ok (U256.of_be_bytes bytes)

let bool_of_word bytes =
  match U256.of_be_bytes bytes with
  | Error _ -> Error Invalid_bool
  | Ok number when U256.equal number U256.zero -> Ok false
  | Ok number when U256.equal number U256.one -> Ok true
  | Ok _ -> Error Invalid_bool

let decode_uint bits bytes =
  let value = U256.to_z (u256_of_word bytes) in
  let limit = Z.shift_left Z.one bits in
  if Z.compare value limit >= 0 then
    Error (Integer_out_of_range { bits; value = Z.to_string value })
  else Ok (Internal.ok (U256.of_z value))

let decode_int bits bytes =
  match I256.of_be_bytes bytes with
  | Error _ -> Error (Invalid_bits bits)
  | Ok value ->
      let limit = Z.shift_left Z.one (bits - 1) in
      let value_z = I256.to_z value in
      if Z.compare value_z (Z.neg limit) < 0 || Z.compare value_z limit >= 0
      then Error (Integer_out_of_range { bits; value = Z.to_string value_z })
      else Ok value

let decode_base : type a. a ty -> string -> (a, error) result =
 fun ty bytes ->
  match ty with
  | Address -> (
      match String.sub bytes 0 12 with
      | prefix when prefix <> zeros 12 -> Error (Non_canonical_padding 0)
      | _ -> (
          match Address.of_bytes (String.sub bytes 12 20) with
          | Ok address -> Ok address
          | Error _ -> Error (Non_canonical_padding 0)))
  | Bool -> bool_of_word bytes
  | Uint bits ->
      if not (valid_bits bits) then Error (Invalid_bits bits)
      else decode_uint bits bytes
  | Int bits ->
      if not (valid_bits bits) then Error (Invalid_bits bits)
      else decode_int bits bytes
  | Uint_small bits -> (
      match check_small_bits bits with
      | Error error -> Error error
      | Ok bits -> (
          match decode_uint bits bytes with
          | Error _ as error -> error
          | Ok value -> (
              match U256.to_int value with
              | Some value -> Ok value
              | None -> Error (Invalid_bits bits))))
  | Int_small bits -> (
      match check_small_bits bits with
      | Error error -> Error error
      | Ok bits -> (
          match decode_int bits bytes with
          | Error _ as error -> error
          | Ok value -> (
              match I256.to_int value with
              | Some value -> Ok value
              | None -> Error (Invalid_bits bits))))
  | Fixed_bytes length -> (
      match check_fixed_bytes length with
      | Error error -> Error error
      | Ok length -> (
          match
            zero_padding bytes ~offset:length ~length:(word_size - length)
          with
          | Error _ as error -> error
          | Ok () -> Ok (String.sub bytes 0 length)))
  | _ -> invalid_arg "Abi.decode_base: not a base type"

type limits = { max_input_bytes : int; max_array_length : int; max_depth : int }

let default_limits =
  {
    max_input_bytes = 16 * 1024 * 1024;
    max_array_length = 1_000_000;
    max_depth = 32;
  }

let decode_string data ~start ~limit =
  match word data ~offset:start ~limit with
  | Error _ as error -> error
  | Ok length_word -> (
      match U256.to_int (u256_of_word length_word) with
      | None -> Error Too_large
      | Some length -> (
          let data_start = start + word_size in
          if length < 0 || length > limit - data_start then
            Error (Unexpected_end data_start)
          else
            let padded = padded_length length in
            if padded > limit - data_start then
              Error (Unexpected_end data_start)
            else
              match
                zero_padding data ~offset:(data_start + length)
                  ~length:(padded - length)
              with
              | Error _ as error -> error
              | Ok () ->
                  Ok (String.sub data data_start length, data_start + padded)))

let rec decode_content : type a.
    limits ->
    depth:int ->
    a ty ->
    string ->
    start:int ->
    limit:int ->
    (a * int, error) result =
 fun limits ~depth ty data ~start ~limit ->
  match ty with
  | Address | Bool | Uint _ | Int _ | Uint_small _ | Int_small _ | Fixed_bytes _
    -> (
      match word data ~offset:start ~limit with
      | Error _ as error -> error
      | Ok bytes -> (
          match decode_base ty bytes with
          | Error _ as error -> error
          | Ok value -> Ok (value, start + word_size)))
  | String -> decode_string data ~start ~limit
  | Bytes -> decode_string data ~start ~limit
  | Array element -> (
      if depth >= limits.max_depth then Error Too_deep
      else
        match word data ~offset:start ~limit with
        | Error _ as error -> error
        | Ok length_word -> (
            match U256.to_int (u256_of_word length_word) with
            | None -> Error Too_many_items
            | Some length -> (
                let content_start = start + word_size in
                let minimum = head_size element in
                if
                  length < 0
                  || length > limits.max_array_length
                  || (minimum > 0 && length > (limit - content_start) / minimum)
                then Error Too_many_items
                else
                  match
                    decode_elements limits ~depth:(depth + 1) element data
                      ~start:content_start ~limit length
                  with
                  | Error _ as error -> error
                  | Ok (values, next) -> Ok (values, next))))
  | Fixed_array (count, element) ->
      if depth >= limits.max_depth then Error Too_deep
      else if count < 0 || count > limits.max_array_length then
        Error Too_many_items
      else
        let minimum = head_size element in
        if minimum > 0 && count > (limit - start) / minimum then
          Error Too_many_items
        else
          decode_elements limits ~depth:(depth + 1) element data ~start ~limit
            count
  | Record { record_fields; record_make; _ } ->
      if depth >= limits.max_depth then Error Too_deep
      else
        decode_fields limits ~depth:(depth + 1) record_fields data ~start ~limit
          record_make

and decode_elements : type a.
    limits ->
    depth:int ->
    a ty ->
    string ->
    start:int ->
    limit:int ->
    int ->
    (a list * int, error) result =
 fun limits ~depth element data ~start ~limit count ->
  let element_dynamic = is_dynamic element in
  let element_head = head_size element in
  let head_length = count * element_head in
  let cursor = ref start in
  let tail = ref (start + head_length) in
  let values = ref ([] : a list) in
  let error = ref None in
  for _ = 1 to count do
    if !error = None then
      if element_dynamic then
        match offset_of_word data ~offset:!cursor ~limit with
        | Error item_error -> error := Some item_error
        | Ok offset -> (
            if start + offset <> !tail then
              error := Some (Non_canonical_offset !cursor)
            else
              match
                decode_content limits ~depth element data ~start:!tail ~limit
              with
              | Error item_error -> error := Some item_error
              | Ok (value, next) ->
                  values := List.cons value !values;
                  tail := next;
                  cursor := !cursor + word_size)
      else
        match
          decode_content limits ~depth element data ~start:!cursor ~limit
        with
        | Error item_error -> error := Some item_error
        | Ok (value, next) ->
            values := List.cons value !values;
            cursor := next
  done;
  match !error with
  | Some error -> Error error
  | None -> Ok (List.rev !values, !tail)

and decode_fields : type r k.
    limits ->
    depth:int ->
    (r, k) fields ->
    string ->
    start:int ->
    limit:int ->
    k ->
    (r * int, error) result =
 fun limits ~depth fields data ~start ~limit make ->
  let head_length = head_size_fields fields in
  let rec loop : type r k.
      (r, k) fields -> k -> int -> int -> (r * int, error) result =
   fun fields make cursor tail ->
    match fields with
    | Nil -> Ok (make, tail)
    | Cons (field, rest) -> (
        if is_dynamic field.field_ty then
          match offset_of_word data ~offset:cursor ~limit with
          | Error error -> Error error
          | Ok offset -> (
              if start + offset <> tail then Error (Non_canonical_offset cursor)
              else
                match
                  decode_content limits ~depth field.field_ty data ~start:tail
                    ~limit
                with
                | Error error -> Error error
                | Ok (value, next) ->
                    loop rest (make value) (cursor + word_size) next)
        else
          match
            decode_content limits ~depth field.field_ty data ~start:cursor
              ~limit
          with
          | Error error -> Error error
          | Ok (value, next) -> loop rest (make value) next tail)
  in
  loop fields make start (start + head_length)

let decode_value : type a.
    limits ->
    depth:int ->
    a ty ->
    string ->
    start:int ->
    limit:int ->
    (a * int, error) result =
 fun limits ~depth ty data ~start ~limit ->
  if is_dynamic ty then
    match offset_of_word data ~offset:start ~limit with
    | Error _ as error -> error
    | Ok offset ->
        if offset <> word_size then Error (Non_canonical_offset start)
        else decode_content limits ~depth ty data ~start:(start + offset) ~limit
  else decode_content limits ~depth ty data ~start ~limit

let decode ?(limits = default_limits) ty input =
  if
    limits.max_input_bytes < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Abi.decode: negative limit";
  if String.length input > limits.max_input_bytes then Error Too_large
  else
    match validate_witness ty with
    | Error _ as error -> error
    | Ok () -> (
        match
          decode_value limits ~depth:0 ty input ~start:0
            ~limit:(String.length input)
        with
        | Error _ as error -> error
        | Ok (value, next) ->
            if next = String.length input then Ok value
            else Error (Trailing_bytes (String.length input - next)))

let decode_tuple ?(limits = default_limits) ty input =
  if
    limits.max_input_bytes < 0
    || limits.max_array_length < 0
    || limits.max_depth < 0
  then invalid_arg "Abi.decode_tuple: negative limit";
  if String.length input > limits.max_input_bytes then Error Too_large
  else if limits.max_depth = 0 then Error Too_deep
  else
    match ty with
    | Record { record_fields; record_make; _ } -> (
        match validate_witness ty with
        | Error _ as error -> error
        | Ok () -> (
            match
              decode_fields limits ~depth:1 record_fields input ~start:0
                ~limit:(String.length input) record_make
            with
            | Error _ as error -> error
            | Ok (value, next) ->
                if next = String.length input then Ok value
                else Error (Trailing_bytes (String.length input - next))))
    | _ -> invalid_arg "Abi.decode_tuple: not a record witness"

(* Events. *)

type event_param =
  | Event_param : { name : string; indexed : bool; ty : 'a ty } -> event_param

let event_param name ~indexed ty = Event_param { name; indexed; ty }

let pp_event_param ppf (Event_param param) =
  Format.fprintf ppf "%s%s: %a"
    (if param.indexed then "indexed " else "")
    param.name pp_ty param.ty

let equal_event_param (Event_param left) (Event_param right) =
  String.equal left.name right.name
  && Bool.equal left.indexed right.indexed
  && String.equal (type_string left.ty) (type_string right.ty)

let event_signature name params =
  let types =
    List.map (fun (Event_param param) -> type_string param.ty) params
  in
  name ^ "(" ^ String.concat "," types ^ ")"

let event_topic name params = Keccak.hash (event_signature name params)

let is_value_type : type a. a ty -> bool = function
  | Address | Bool | Uint _ | Int _ | Uint_small _ | Int_small _ | Fixed_bytes _
    ->
      true
  | String | Bytes | Array _ | Fixed_array _ | Record _ -> false

let rec encode_indexed_in_place : type a.
    Buffer.t -> a ty -> a -> (unit, error) result =
 fun buffer ty value ->
  match ty with
  | Address | Bool | Uint _ | Int _ | Uint_small _ | Int_small _ | Fixed_bytes _
    -> (
      match encode_slot ty value with
      | Ok (Static word) ->
          Buffer.add_string buffer word;
          Ok ()
      | Ok (Dynamic _) ->
          invalid_arg "Abi.indexed_topic: value type encoded as dynamic"
      | Error _ as error -> error)
  | String ->
      let length = String.length value in
      Buffer.add_string buffer value;
      Buffer.add_string buffer (zeros (padded_length length - length));
      Ok ()
  | Bytes ->
      let length = String.length value in
      Buffer.add_string buffer value;
      Buffer.add_string buffer (zeros (padded_length length - length));
      Ok ()
  | Array element ->
      List.fold_left
        (fun acc item ->
          let* () = acc in
          encode_indexed_in_place buffer element item)
        (Ok ()) value
  | Fixed_array (count, element) ->
      let actual = List.length value in
      if actual <> count then
        Error (Wrong_array_length { expected = count; actual })
      else
        List.fold_left
          (fun acc item ->
            let* () = acc in
            encode_indexed_in_place buffer element item)
          (Ok ()) value
  | Record { record_fields; _ } ->
      encode_indexed_fields buffer record_fields value

and encode_indexed_fields : type r k.
    Buffer.t -> (r, k) fields -> r -> (unit, error) result =
 fun buffer fields record ->
  match fields with
  | Nil -> Ok ()
  | Cons (field, rest) ->
      let* () =
        encode_indexed_in_place buffer field.field_ty (field.field_get record)
      in
      encode_indexed_fields buffer rest record

let indexed_topic : type a. a ty -> a -> (Hash.t, error) result =
 fun ty value ->
  let* () = validate_witness ty in
  match ty with
  | String -> Ok (Keccak.hash value)
  | Bytes -> Ok (Keccak.hash value)
  | Address | Bool | Uint _ | Int _ | Uint_small _ | Int_small _ | Fixed_bytes _
    -> (
      match encode_slot ty value with
      | Error _ as error -> error
      | Ok (Static encoding) -> Ok (Internal.ok (Hash.of_bytes encoding))
      | Ok (Dynamic _) ->
          invalid_arg "Abi.indexed_topic: value type encoded as dynamic")
  | Array _ | Fixed_array _ | Record _ ->
      let buffer = Buffer.create 64 in
      let+ () = encode_indexed_in_place buffer ty value in
      Keccak.hash (Buffer.contents buffer)

(* Standard revert data. *)

type revert =
  | Reason of string
  | Panic of U256.t
  | Custom of { selector : string; data : string }
  | Empty

let error_selector =
  String.sub (Hash.to_bytes (Keccak.hash "Error(string)")) 0 4

let panic_selector =
  String.sub (Hash.to_bytes (Keccak.hash "Panic(uint256)")) 0 4

let encode_reason message = error_selector ^ Internal.ok (encode String message)
let encode_panic code = panic_selector ^ Internal.ok (encode (Uint 256) code)

let equal_revert left right =
  match (left, right) with
  | Reason left, Reason right -> String.equal left right
  | Panic left, Panic right -> U256.equal left right
  | Custom left, Custom right ->
      String.equal left.selector right.selector
      && String.equal left.data right.data
  | Empty, Empty -> true
  | _ -> false

let pp_revert ppf = function
  | Reason reason -> Format.fprintf ppf "Error(%S)" reason
  | Panic code -> Format.fprintf ppf "Panic(%a)" U256.pp code
  | Custom custom ->
      Format.fprintf ppf "Custom(selector=%s, data=%s)"
        (Hex.encode custom.selector)
        (Hex.encode custom.data)
  | Empty -> Format.pp_print_string ppf "Empty"

let decode_revert data =
  let length = String.length data in
  if length = 0 then Empty
  else if length < 4 then Custom { selector = data; data = "" }
  else
    let selector = String.sub data 0 4 in
    let payload = String.sub data 4 (length - 4) in
    if String.equal selector error_selector then
      match decode String payload with
      | Ok reason -> Reason reason
      | Error _ -> Custom { selector; data = payload }
    else if String.equal selector panic_selector then
      match decode (Uint 256) payload with
      | Ok code -> Panic code
      | Error _ -> Custom { selector; data = payload }
    else Custom { selector; data = payload }
