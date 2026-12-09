type error =
  | Empty
  | Invalid_character of int
  | Multiple_points
  | Missing_digits
  | Negative
  | Too_many_decimals
  | Overflow

let pp_error ppf = function
  | Empty -> Format.pp_print_string ppf "empty decimal amount"
  | Invalid_character index ->
      Format.fprintf ppf "invalid character at offset %d" index
  | Multiple_points -> Format.pp_print_string ppf "multiple decimal points"
  | Missing_digits -> Format.pp_print_string ppf "missing digits"
  | Negative -> Format.pp_print_string ppf "negative amount"
  | Too_many_decimals -> Format.pp_print_string ppf "too many decimal places"
  | Overflow -> Format.pp_print_string ppf "amount is too large"

let check_decimals decimals =
  if decimals < 0 || decimals > 255 then
    invalid_arg "Units: decimals must be between 0 and 255"

let scale decimals = Z.pow (Z.of_int 10) decimals
let is_digit = function '0' .. '9' -> true | _ -> false

let parse ?(decimals = 18) text =
  check_decimals decimals;
  let text_length = String.length text in
  if text_length = 0 then Error Empty
  else if text.[0] = '-' then Error Negative
  else
    let point = ref (-1) in
    let error = ref None in
    String.iteri
      (fun index character ->
        if character = '.' then
          if !point >= 0 then (
            if !error = None then error := Some Multiple_points)
          else point := index
        else if not (is_digit character) then
          if !error = None then error := Some (Invalid_character index))
      text;
    match !error with
    | Some error -> Error error
    | None -> (
        let integer_part, fractional_part =
          if !point < 0 then (text, "")
          else
            ( String.sub text 0 !point,
              String.sub text (!point + 1) (text_length - !point - 1) )
        in
        if String.length integer_part = 0 && String.length fractional_part = 0
        then Error Missing_digits
        else
          let fractional_length = String.length fractional_part in
          let kept_length = min fractional_length decimals in
          let excess_is_zero =
            let rec check index =
              if index = fractional_length then true
              else if fractional_part.[index] = '0' then check (index + 1)
              else false
            in
            check kept_length
          in
          if fractional_length > decimals && not excess_is_zero then
            Error Too_many_decimals
          else
            let significant_integer_digits =
              let rec count index =
                if
                  index < String.length integer_part
                  && integer_part.[index] = '0'
                then count (index + 1)
                else String.length integer_part - index
              in
              count 0
            in
            if significant_integer_digits > 78 then Error Overflow
            else
              let integer_value =
                if String.length integer_part = 0 then Z.zero
                else Z.of_string integer_part
              in
              let fractional_value =
                if kept_length = 0 then Z.zero
                else Z.of_string (String.sub fractional_part 0 kept_length)
              in
              let fractional_scale = scale (decimals - kept_length) in
              let value =
                Z.add
                  (Z.mul integer_value (scale decimals))
                  (Z.mul fractional_value fractional_scale)
              in
              match U256.of_z value with
              | Ok value -> Ok value
              | Error `Out_of_range -> Error Overflow)

let format ?(decimals = 18) number =
  check_decimals decimals;
  let value = U256.to_z number in
  let divisor = scale decimals in
  let integer_part = Z.div value divisor in
  let remainder = Z.rem value divisor in
  if Z.equal remainder Z.zero then Z.to_string integer_part
  else
    let fractional = Z.to_string remainder in
    let padding = String.make (decimals - String.length fractional) '0' in
    let fractional = padding ^ fractional in
    let rec trim index =
      if index > 0 && fractional.[index - 1] = '0' then trim (index - 1)
      else index
    in
    let length = trim (String.length fractional) in
    Z.to_string integer_part ^ "." ^ String.sub fractional 0 length

let parse_ether = parse ~decimals:18
let format_ether = format ~decimals:18
let parse_gwei = parse ~decimals:9
let format_gwei = format ~decimals:9
