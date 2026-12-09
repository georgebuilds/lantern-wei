type t = string
type error = Hex of Hex.error | Wrong_length of int | Bad_checksum

let length = 20

let pp_error ppf = function
  | Hex error -> Hex.pp_error ppf error
  | Wrong_length length ->
      Format.fprintf ppf
        "wrong length: expected 20 bytes or 40 hexadecimal characters, got %d"
        length
  | Bad_checksum -> Format.pp_print_string ppf "invalid EIP-55 checksum"

let hex_value = function
  | '0' .. '9' as character -> Char.code character - Char.code '0'
  | 'a' .. 'f' as character -> Char.code character - Char.code 'a' + 10
  | 'A' .. 'F' as character -> Char.code character - Char.code 'A' + 10
  | _ -> -1

let strip_prefix text =
  let text_length = String.length text in
  if text_length >= 2 && text.[0] = '0' && (text.[1] = 'x' || text.[1] = 'X')
  then (String.sub text 2 (text_length - 2), 2)
  else (text, 0)

let of_bytes bytes =
  let actual = String.length bytes in
  if actual = length then Ok bytes else Error (Wrong_length actual)

let decode_hex body offset =
  let body_length = String.length body in
  if body_length <> 40 then Error (Wrong_length body_length)
  else
    let rec validate index =
      if index = body_length then Ok ()
      else if hex_value body.[index] < 0 then
        Error (Hex (Hex.Invalid_char (index + offset)))
      else validate (index + 1)
    in
    match validate 0 with
    | Error _ as error -> error
    | Ok () ->
        let bytes = Bytes.create length in
        for index = 0 to length - 1 do
          let high = hex_value body.[index * 2] in
          let low = hex_value body.[(index * 2) + 1] in
          Bytes.set bytes index (Char.chr ((high * 16) + low))
        done;
        Ok (Bytes.unsafe_to_string bytes)

(* Apply the EIP-55 case rule to a lowercase hexadecimal address body. *)
let checksum_body body =
  let digest = Hash.to_bytes (Keccak.hash body) in
  String.mapi
    (fun index character ->
      match character with
      | 'a' .. 'f' ->
          let byte = Char.code digest.[index / 2] in
          let nibble = if index mod 2 = 0 then byte lsr 4 else byte land 0x0f in
          if nibble >= 8 then Char.uppercase_ascii character else character
      | _ -> character)
    body

let of_string text =
  let body, offset = strip_prefix text in
  match decode_hex body offset with
  | Error _ as error -> error
  | Ok bytes ->
      let has_lower = ref false in
      let has_upper = ref false in
      String.iter
        (function
          | 'a' .. 'f' -> has_lower := true
          | 'A' .. 'F' -> has_upper := true
          | _ -> ())
        body;
      if (not !has_lower) || not !has_upper then Ok bytes
      else if String.equal (checksum_body (String.lowercase_ascii body)) body
      then Ok bytes
      else Error Bad_checksum

let to_bytes address = address
let to_hex address = Hex.encode address

let to_checksum address =
  let body = checksum_body (String.sub (Hex.encode address) 2 (length * 2)) in
  "0x" ^ body

let zero = String.make length '\000'
let equal = String.equal
let compare = String.compare
let pp ppf address = Format.pp_print_string ppf (to_checksum address)

let bytes_of_z number =
  if Z.sign number < 0 then invalid_arg "Address: negative integer";
  if Z.equal number Z.zero then ""
  else
    let byte_length = (Z.numbits number + 7) / 8 in
    let bytes = Bytes.create byte_length in
    let remaining = ref number in
    for index = byte_length - 1 downto 0 do
      Bytes.set bytes index
        (Char.chr (Z.to_int (Z.logand !remaining (Z.of_int 0xff))));
      remaining := Z.shift_right !remaining 8
    done;
    Bytes.unsafe_to_string bytes

let address_of_digest digest =
  match of_bytes (String.sub digest 12 length) with
  | Ok address -> address
  | Error _ -> assert false

let create ~sender ~nonce =
  if Z.sign nonce < 0 then invalid_arg "Address.create: negative nonce";
  let payload =
    Rlp.encode
      (Rlp.List [ Rlp.String (to_bytes sender); Rlp.String (bytes_of_z nonce) ])
  in
  address_of_digest (Hash.to_bytes (Keccak.hash payload))

let create2 ~deployer ~salt ~init_code_hash =
  let payload =
    String.concat ""
      [
        "\xff";
        to_bytes deployer;
        Hash.to_bytes salt;
        Hash.to_bytes init_code_hash;
      ]
  in
  address_of_digest (Hash.to_bytes (Keccak.hash payload))

module Map = Map.Make (struct
  type nonrec t = t

  let compare = compare
end)
