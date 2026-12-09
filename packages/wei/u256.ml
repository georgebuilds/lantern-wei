type t = Z.t

exception Overflow

let width = 256
let two_256 = Z.shift_left Z.one width
let max_z = Z.pred two_256
let zero = Z.zero
let one = Z.one
let max_value = max_z

let in_range number =
  Z.compare number Z.zero >= 0 && Z.compare number max_z <= 0

let of_z number = if in_range number then Ok number else Error `Out_of_range
let of_int number = of_z (Z.of_int number)

let is_decimal text =
  String.length text > 0
  && String.for_all (function '0' .. '9' -> true | _ -> false) text

let is_hex_digit = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let parse_hex text =
  (* [0x] plus at most 64 digits is 66 characters. Reject longer input before
     allocating a substring or a bignum. *)
  if String.length text > 66 then Error `Invalid
  else
    let payload = String.sub text 2 (String.length text - 2) in
    if
      String.length payload = 0
      || String.length payload > 64
      || not (String.for_all is_hex_digit payload)
    then Error `Invalid
    else
      let number = Z.of_string_base 16 (String.lowercase_ascii payload) in
      of_z number

(* [2^256 - 1] has 78 decimal digits. Reject longer well-formed input before
   [Z.of_string] parses an attacker-sized bignum. *)
let max_decimal_digits = 78

let of_string text =
  if
    String.length text >= 2
    && text.[0] = '0'
    && (text.[1] = 'x' || text.[1] = 'X')
  then parse_hex text
  else if not (is_decimal text) then Error `Invalid
  else if String.length text > max_decimal_digits then Error `Out_of_range
  else
    match of_z (Z.of_string text) with
    | Ok number -> Ok number
    | Error `Out_of_range -> Error `Out_of_range

let to_z number = number
let to_string = Z.to_string
let to_hex number = Hex.encode_quantity number

let to_be_bytes number =
  let bytes = Bytes.make 32 '\000' in
  let remaining = ref number in
  for index = 31 downto 0 do
    Bytes.set bytes index
      (Char.chr (Z.to_int (Z.logand !remaining (Z.of_int 0xff))));
    remaining := Z.shift_right !remaining 8
  done;
  Bytes.unsafe_to_string bytes

let of_be_bytes bytes =
  if String.length bytes <> 32 then Error `Invalid
  else
    let number = ref Z.zero in
    String.iter
      (fun character ->
        number :=
          Z.add (Z.shift_left !number 8) (Z.of_int (Char.code character)))
      bytes;
    Ok !number

let to_int number =
  if Z.compare number (Z.of_int max_int) <= 0 then Some (Z.to_int number)
  else None

let check number = if in_range number then number else raise Overflow
let add left right = check (Z.add left right)

let sub left right =
  if Z.compare left right < 0 then raise Overflow else Z.sub left right

let mul left right = check (Z.mul left right)
let div left right = Z.div left right
let rem left right = Z.rem left right
let wrap number = Z.erem number two_256
let add_wrapping left right = wrap (Z.add left right)
let sub_wrapping left right = wrap (Z.sub left right)
let mul_wrapping left right = wrap (Z.mul left right)

let mul_div left right divisor ~rounding =
  if Z.equal divisor Z.zero then raise Division_by_zero;
  let product = Z.mul left right in
  let quotient =
    match rounding with
    | `Down -> Z.div product divisor
    | `Up -> Z.cdiv product divisor
  in
  check quotient

let equal = Z.equal
let compare = Z.compare
let pp ppf number = Format.pp_print_string ppf (Z.to_string number)
