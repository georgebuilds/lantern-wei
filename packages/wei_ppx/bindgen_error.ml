open Wei

type t =
  | Io of { path : string; message : string }
  | Json of { path : string; message : string }
  | Abi of { path : string; error : Abi_json.parse_error }
  | Shape of { path : string; message : string }
  | Generate of string

let pp formatter = function
  | Io { path; message } -> Format.fprintf formatter "%s: %s" path message
  | Json { path; message } ->
      Format.fprintf formatter "%s: invalid JSON: %s" path message
  | Abi { path; error } ->
      Format.fprintf formatter "%s: invalid ABI: %a" path Abi_json.pp_error
        error
  | Shape { path; message } -> Format.fprintf formatter "%s: %s" path message
  | Generate message -> Format.pp_print_string formatter message

let message error = Format.asprintf "%a" pp error
