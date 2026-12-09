(* Strict JSON helpers for the RPC codecs. Field paths are carried explicitly
   so that a decoder reports [block.parentHash] rather than just [parentHash]. *)

let member name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let type_name = function
  | `Null -> "null"
  | `Bool _ -> "a boolean"
  | `Int _ | `Intlit _ -> "an integer"
  | `Float _ -> "a number"
  | `String _ -> "a string"
  | `Assoc _ -> "an object"
  | `List _ -> "an array"
  | `Tuple _ -> "a tuple"
  | `Variant _ -> "a variant"

let error path expected json =
  Error (Format.asprintf "%s must be %s, not %s" path expected (type_name json))

let required path name json =
  match member name json with
  | Some value -> Ok value
  | None -> Error (Format.asprintf "%s.%s is missing" path name)

let field path name decode json =
  let ( let* ) = Result.bind in
  let* value = required path name json in
  decode (path ^ "." ^ name) value

let string path = function
  | `String value -> Ok value
  | json -> error path "a string" json

let bool path = function
  | `Bool value -> Ok value
  | json -> error path "a boolean" json

let float path = function
  | `Float value -> Ok value
  | `Int value -> Ok (float_of_int value)
  | `Intlit value -> (
      match float_of_string_opt value with
      | Some value -> Ok value
      | None -> error path "a number" (`Intlit value))
  | json -> error path "a number" json

let hex_error path = function
  | Ok value -> Ok value
  | Error error ->
      Error
        (Format.asprintf "%s is not valid hexadecimal: %a" path Hex.pp_error
           error)

let quantity path json =
  match string path json with
  | Error _ as error -> error
  | Ok text -> hex_error path (Hex.decode_quantity text)

let u256 path json =
  match quantity path json with
  | Error _ as error -> error
  | Ok value -> (
      match U256.of_z value with
      | Ok value -> Ok value
      | Error `Out_of_range ->
          Error (Format.asprintf "%s is outside the 256-bit range" path))

let hash path json =
  match string path json with
  | Error _ as error -> error
  | Ok text -> (
      match Hash.of_hex text with
      | Ok value -> Ok value
      | Error error ->
          Error
            (Format.asprintf "%s is not a 32-byte hash: %a" path Hash.pp_error
               error))

let address path json =
  match string path json with
  | Error _ as error -> error
  | Ok text -> (
      match Address.of_string text with
      | Ok value -> Ok value
      | Error error ->
          Error
            (Format.asprintf "%s is not an address: %a" path Address.pp_error
               error))

let data path json =
  match string path json with
  | Error _ as error -> error
  | Ok text -> hex_error path (Hex.decode text)

let list path element = function
  | `List values ->
      let rec loop index acc = function
        | [] -> Ok (List.rev acc)
        | value :: rest -> (
            match element value with
            | Ok value -> loop (index + 1) (value :: acc) rest
            | Error reason ->
                Error (Format.asprintf "%s[%d]: %s" path index reason))
      in
      loop 0 [] values
  | json -> error path "an array" json

let field_list path name element json =
  let ( let* ) = Result.bind in
  let* value = required path name json in
  list (path ^ "." ^ name) element value

let option decode = function
  | `Null -> Ok None
  | value -> (
      match decode value with
      | Ok value -> Ok (Some value)
      | Error _ as error -> error)
