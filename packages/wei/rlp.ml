type t = String of string | List of t list

type error =
  | Truncated
  | Non_canonical of int
  | Trailing_bytes of int
  | Too_deep
  | Too_large
  | Too_many_items

type limits = { max_depth : int; max_size : int; max_items : int }

let default_limits =
  { max_depth = 32; max_size = 16 * 1024 * 1024; max_items = 65536 }

let pp_error ppf = function
  | Truncated -> Format.pp_print_string ppf "truncated RLP input"
  | Non_canonical offset ->
      Format.fprintf ppf "non-canonical RLP encoding at offset %d" offset
  | Trailing_bytes count ->
      Format.fprintf ppf "%d trailing byte(s) after the RLP value" count
  | Too_deep -> Format.pp_print_string ppf "RLP nesting is too deep"
  | Too_large -> Format.pp_print_string ppf "RLP payload is too large"
  | Too_many_items -> Format.pp_print_string ppf "RLP has too many items"

let equal left right =
  let rec equal left right =
    match (left, right) with
    | String left, String right -> String.equal left right
    | List left, List right ->
        List.length left = List.length right && List.for_all2 equal left right
    | String _, List _ | List _, String _ -> false
  in
  equal left right

let pp ppf value =
  let rec pp ppf = function
    | String bytes -> Format.pp_print_string ppf (Hex.encode bytes)
    | List values ->
        Format.pp_print_string ppf "[";
        List.iteri
          (fun index value ->
            if index > 0 then Format.pp_print_string ppf ", ";
            pp ppf value)
          values;
        Format.pp_print_string ppf "]"
  in
  pp ppf value

type parser = {
  input : string;
  input_length : int;
  limits : limits;
  mutable items : int;
}

(* Read a big-endian length that occupies [count] bytes. The caller has
   checked that those bytes are inside the current bound. *)
let read_length parser ~offset ~count ~limit =
  let max_size = Int64.of_int parser.limits.max_size in
  let rec loop index accumulator =
    if index = count then Ok accumulator
    else if Int64.compare accumulator (Int64.div max_size 256L) > 0 then
      Error Too_large
    else
      let byte = Char.code parser.input.[offset + index] in
      loop (index + 1)
        (Int64.add (Int64.mul accumulator 256L) (Int64.of_int byte))
  in
  match loop 0 0L with
  | Error _ as error -> error
  | Ok length ->
      if Int64.compare length max_size > 0 then Error Too_large
      else if Int64.compare length (Int64.of_int (limit - offset - count)) > 0
      then Error Truncated
      else Ok (Int64.to_int length, offset + count)

let rec parse_item parser ~depth ~offset ~limit =
  parser.items <- parser.items + 1;
  if parser.items > parser.limits.max_items then Error Too_many_items
  else if offset >= limit then Error Truncated
  else
    let prefix = Char.code parser.input.[offset] in
    if prefix < 0x80 then
      if parser.limits.max_size < 1 then Error Too_large
      else Ok (String (String.make 1 (Char.chr prefix)), offset + 1)
    else if prefix <= 0xb7 then
      let payload_length = prefix - 0x80 in
      let payload_offset = offset + 1 in
      if payload_length > parser.limits.max_size then Error Too_large
      else if payload_offset + payload_length > limit then Error Truncated
      else if payload_length = 1 then
        let byte = Char.code parser.input.[payload_offset] in
        if byte < 0x80 then Error (Non_canonical offset)
        else
          Ok
            ( String (String.sub parser.input payload_offset 1),
              payload_offset + 1 )
      else
        Ok
          ( String (String.sub parser.input payload_offset payload_length),
            payload_offset + payload_length )
    else if prefix <= 0xbf then
      let length_of_length = prefix - 0xb7 in
      if offset + 1 + length_of_length > limit then Error Truncated
      else if parser.input.[offset + 1] = '\000' then
        Error (Non_canonical offset)
      else
        match
          read_length parser ~offset:(offset + 1) ~count:length_of_length ~limit
        with
        | Error _ as error -> error
        | Ok (payload_length, payload_offset) ->
            if payload_length < 56 then Error (Non_canonical offset)
            else if payload_offset + payload_length > limit then Error Truncated
            else
              Ok
                ( String (String.sub parser.input payload_offset payload_length),
                  payload_offset + payload_length )
    else if prefix <= 0xf7 then
      if depth >= parser.limits.max_depth then Error Too_deep
      else
        let payload_length = prefix - 0xc0 in
        if payload_length > parser.limits.max_size then Error Too_large
        else
          parse_list parser ~depth ~payload_offset:(offset + 1) ~payload_length
            ~limit
    else
      let length_of_length = prefix - 0xf7 in
      if depth >= parser.limits.max_depth then Error Too_deep
      else if offset + 1 + length_of_length > limit then Error Truncated
      else if parser.input.[offset + 1] = '\000' then
        Error (Non_canonical offset)
      else
        match
          read_length parser ~offset:(offset + 1) ~count:length_of_length ~limit
        with
        | Error _ as error -> error
        | Ok (payload_length, payload_offset) ->
            if payload_length < 56 then Error (Non_canonical offset)
            else parse_list parser ~depth ~payload_offset ~payload_length ~limit

and parse_list parser ~depth ~payload_offset ~payload_length ~limit =
  if payload_offset + payload_length > limit then Error Truncated
  else
    let list_limit = payload_offset + payload_length in
    let rec loop offset accumulator =
      if offset = list_limit then Ok (List (List.rev accumulator), offset)
      else if offset > list_limit then Error Truncated
      else
        match
          parse_item parser ~depth:(depth + 1) ~offset ~limit:list_limit
        with
        | Error _ as error -> error
        | Ok (item, next) -> loop next (item :: accumulator)
    in
    match loop payload_offset [] with
    | Error _ as error -> error
    | Ok (value, _) -> Ok (value, list_limit)

let decode ?(limits = default_limits) input =
  if limits.max_depth < 0 then invalid_arg "Rlp.decode: negative max_depth";
  if limits.max_size < 0 then invalid_arg "Rlp.decode: negative max_size";
  if limits.max_items < 0 then invalid_arg "Rlp.decode: negative max_items";
  let parser =
    { input; input_length = String.length input; limits; items = 0 }
  in
  match parse_item parser ~depth:0 ~offset:0 ~limit:parser.input_length with
  | Error _ as error -> error
  | Ok (value, offset) ->
      let trailing = parser.input_length - offset in
      if trailing = 0 then Ok value else Error (Trailing_bytes trailing)

let add_length buffer base long_base length =
  if length <= 55 then Buffer.add_char buffer (Char.chr (base + length))
  else
    let rec digits number accumulator =
      if number = 0 then accumulator
      else digits (number lsr 8) (Char.chr (number land 0xff) :: accumulator)
    in
    let length_bytes = digits length [] in
    Buffer.add_char buffer (Char.chr (long_base + List.length length_bytes));
    List.iter (Buffer.add_char buffer) length_bytes

let encode value =
  let rec encode_into buffer = function
    | String bytes ->
        let length = String.length bytes in
        if length = 1 && Char.code bytes.[0] < 0x80 then
          Buffer.add_string buffer bytes
        else (
          add_length buffer 0x80 0xb7 length;
          Buffer.add_string buffer bytes)
    | List values ->
        let payload = Buffer.create 64 in
        List.iter (encode_into payload) values;
        add_length buffer 0xc0 0xf7 (Buffer.length payload);
        Buffer.add_buffer buffer payload
  in
  let buffer = Buffer.create 64 in
  encode_into buffer value;
  Buffer.contents buffer
