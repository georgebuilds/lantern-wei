type t = Z.t

exception Overflow

let width = 256
let two_255 = Z.shift_left Z.one 255
let two_256 = Z.shift_left Z.one width
let max_z = Z.pred two_255
let min_z = Z.neg two_255
let zero = Z.zero
let one = Z.one
let min_value = min_z
let max_value = max_z
let in_range number = Z.compare number min_z >= 0 && Z.compare number max_z <= 0
let of_z number = if in_range number then Ok number else Error `Out_of_range
let of_int number = of_z (Z.of_int number)

let parse_hex text =
  if String.length text > 66 then Error `Invalid
  else
    let digits = String.sub text 2 (String.length text - 2) in
    let digits_length = String.length digits in
    let valid =
      digits_length > 0 && digits_length <= 64
      && String.for_all
           (function
             | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false)
           digits
    in
    if not valid then Error `Invalid
    else
      let unsigned = ref Z.zero in
      String.iter
        (fun character ->
          let value =
            match character with
            | '0' .. '9' -> Char.code character - Char.code '0'
            | 'a' .. 'f' -> Char.code character - Char.code 'a' + 10
            | _ -> Char.code character - Char.code 'A' + 10
          in
          unsigned := Z.add (Z.shift_left !unsigned 4) (Z.of_int value))
        digits;
      Ok
        (if Z.compare !unsigned two_255 >= 0 then Z.sub !unsigned two_256
         else !unsigned)

let is_decimal text =
  let digits =
    if String.length text > 0 && text.[0] = '-' then
      String.sub text 1 (String.length text - 1)
    else text
  in
  String.length digits > 0
  && String.for_all (function '0' .. '9' -> true | _ -> false) digits

(* A 256-bit value needs at most 78 decimal digits. [I256] also accepts one
   leading sign for a negative value. Reject longer well-formed input before
   [Z.of_string] parses an attacker-sized bignum. *)
let max_decimal_digits = 78

let decimal_digits text =
  if String.length text > 0 && text.[0] = '-' then String.length text - 1
  else String.length text

let of_string text =
  if
    String.length text >= 2
    && text.[0] = '0'
    && (text.[1] = 'x' || text.[1] = 'X')
  then parse_hex text
  else if not (is_decimal text) then Error `Invalid
  else if decimal_digits text > max_decimal_digits then Error `Out_of_range
  else
    match of_z (Z.of_string text) with
    | Ok number -> Ok number
    | Error `Out_of_range -> Error `Out_of_range

let to_z number = number
let to_string = Z.to_string

let to_be_bytes number =
  let unsigned = if Z.sign number < 0 then Z.add number two_256 else number in
  let bytes = Bytes.make 32 '\000' in
  let remaining = ref unsigned in
  for index = 31 downto 0 do
    Bytes.set bytes index
      (Char.chr (Z.to_int (Z.logand !remaining (Z.of_int 0xff))));
    remaining := Z.shift_right !remaining 8
  done;
  Bytes.unsafe_to_string bytes

let of_be_bytes bytes =
  if String.length bytes <> 32 then Error `Invalid
  else
    let unsigned = ref Z.zero in
    String.iter
      (fun character ->
        unsigned :=
          Z.add (Z.shift_left !unsigned 8) (Z.of_int (Char.code character)))
      bytes;
    Ok
      (if Z.compare !unsigned two_255 >= 0 then Z.sub !unsigned two_256
       else !unsigned)

let to_int number =
  if
    Z.compare number (Z.of_int min_int) >= 0
    && Z.compare number (Z.of_int max_int) <= 0
  then Some (Z.to_int number)
  else None

let check number = if in_range number then number else raise Overflow
let add left right = check (Z.add left right)
let sub left right = check (Z.sub left right)
let mul left right = check (Z.mul left right)
let neg number = if Z.equal number min_z then raise Overflow else Z.neg number
let div left right = check (Z.div left right)
let rem left right = Z.rem left right

let wrap_signed number =
  let remainder = Z.erem number two_256 in
  if Z.compare remainder two_255 >= 0 then Z.sub remainder two_256
  else remainder

let add_wrapping left right = wrap_signed (Z.add left right)
let sub_wrapping left right = wrap_signed (Z.sub left right)
let mul_wrapping left right = wrap_signed (Z.mul left right)
let equal = Z.equal
let compare = Z.compare
let pp ppf number = Format.pp_print_string ppf (Z.to_string number)
