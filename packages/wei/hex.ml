type error =
  | Missing_prefix
  | Odd_length
  | Invalid_char of int
  | Leading_zero
  | Empty_quantity

let pp_error ppf = function
  | Missing_prefix -> Format.pp_print_string ppf "missing 0x prefix"
  | Odd_length -> Format.pp_print_string ppf "odd hexadecimal length"
  | Invalid_char index ->
      Format.fprintf ppf "invalid hexadecimal character at offset %d" index
  | Leading_zero -> Format.pp_print_string ppf "quantity has a leading zero"
  | Empty_quantity -> Format.pp_print_string ppf "quantity is empty"

let has_prefix text =
  String.length text >= 2 && text.[0] = '0' && text.[1] = 'x'

let nibble = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
  | _ -> -1

let hex_digit value =
  if value < 10 then Char.chr (Char.code '0' + value)
  else Char.chr (Char.code 'a' + value - 10)

let check_digits text =
  let rec loop index =
    if index = String.length text then Ok ()
    else if nibble text.[index] < 0 then Error (Invalid_char index)
    else loop (index + 1)
  in
  loop 0

let decode_hex_payload payload offset =
  let length = String.length payload in
  if length mod 2 <> 0 then Error Odd_length
  else
    match check_digits payload with
    | Error (Invalid_char index) -> Error (Invalid_char (index + offset))
    | Error error -> Error error
    | Ok () ->
        let bytes = Bytes.create (length / 2) in
        for index = 0 to Bytes.length bytes - 1 do
          let high = nibble payload.[index * 2] in
          let low = nibble payload.[(index * 2) + 1] in
          Bytes.set bytes index (Char.chr ((high * 16) + low))
        done;
        Ok (Bytes.unsafe_to_string bytes)

let encode bytes =
  let result = Bytes.create (2 + (String.length bytes * 2)) in
  Bytes.set result 0 '0';
  Bytes.set result 1 'x';
  String.iteri
    (fun index character ->
      let code = Char.code character in
      Bytes.set result (2 + (index * 2)) (hex_digit (code / 16));
      Bytes.set result (3 + (index * 2)) (hex_digit (code mod 16)))
    bytes;
  Bytes.unsafe_to_string result

let decode text =
  if not (has_prefix text) then Error Missing_prefix
  else
    let payload = String.sub text 2 (String.length text - 2) in
    decode_hex_payload payload 2

let encode_quantity number =
  if Z.sign number < 0 then invalid_arg "Hex.encode_quantity: negative quantity";
  if Z.equal number Z.zero then "0x0" else "0x" ^ Z.format "%x" number

let decode_quantity text =
  if not (has_prefix text) then Error Missing_prefix
  else
    let payload = String.sub text 2 (String.length text - 2) in
    if String.length payload = 0 then Error Empty_quantity
    else if String.length payload > 1 && payload.[0] = '0' then
      Error Leading_zero
    else
      let rec loop index number =
        if index = String.length payload then Ok number
        else
          let digit = nibble payload.[index] in
          if digit < 0 then Error (Invalid_char (index + 2))
          else
            loop (index + 1)
              (Z.add (Z.mul number (Z.of_int 16)) (Z.of_int digit))
      in
      loop 0 Z.zero
