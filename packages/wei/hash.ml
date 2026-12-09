type t = string
type error = Hex of Hex.error | Wrong_length of int

let length = 32

let pp_error ppf = function
  | Hex error -> Hex.pp_error ppf error
  | Wrong_length length -> Format.fprintf ppf "expected 32 bytes, got %d" length

let of_bytes bytes =
  let actual = String.length bytes in
  if actual = length then Ok bytes else Error (Wrong_length actual)

let of_hex text =
  match Hex.decode text with
  | Error error -> Error (Hex error)
  | Ok bytes -> of_bytes bytes

let to_bytes hash = hash
let to_hex hash = Hex.encode hash
let zero = String.make length '\000'
let equal = String.equal
let compare = String.compare
let pp ppf hash = Format.pp_print_string ppf (to_hex hash)

module Map = Map.Make (struct
  type nonrec t = t

  let compare = compare
end)
