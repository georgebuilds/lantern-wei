type parity = Even | Odd
type t = { r : U256.t; s : U256.t; parity : parity }
type components = { r : U256.t; s : U256.t }
type public_key = string
type secret_key = string

type error =
  | Invalid_r
  | Invalid_s
  | Invalid_compact
  | Invalid_der
  | Invalid_public_key
  | Invalid_secret_key
  | Invalid_seed
  | Invalid_v of int
  | Invalid_length of int
  | Recovery_failed

let pp_error ppf = function
  | Invalid_r -> Format.pp_print_string ppf "r is zero or out of range"
  | Invalid_s -> Format.pp_print_string ppf "s is zero or out of range"
  | Invalid_compact -> Format.pp_print_string ppf "invalid EIP-2098 signature"
  | Invalid_der -> Format.pp_print_string ppf "invalid DER signature"
  | Invalid_public_key -> Format.pp_print_string ppf "invalid public key"
  | Invalid_secret_key -> Format.pp_print_string ppf "invalid secret key"
  | Invalid_seed ->
      Format.pp_print_string ppf "blindness seed must be exactly 32 bytes"
  | Invalid_v v ->
      Format.fprintf ppf
        "signature v must be 0, 1, 27, or 28 for the 65-byte format, got %d" v
  | Invalid_length length ->
      Format.fprintf ppf "expected a 65-byte signature, got %d bytes" length
  | Recovery_failed -> Format.pp_print_string ppf "signature recovery failed"

let order =
  Z.of_string
    "0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141"

let order_u256 = Result.get_ok (U256.of_z order)
let half_order = Z.shift_right order 1

let validate_r r =
  let value = U256.to_z r in
  Z.compare value Z.zero > 0 && Z.compare value order < 0

let of_r_s ~r ~s ~parity =
  if not (validate_r r) then Error Invalid_r
  else if not (validate_r s) then Error Invalid_s
  else Ok ({ r; s; parity } : t)

let of_components components ~parity =
  of_r_s ~r:components.r ~s:components.s ~parity

let r (signature : t) = signature.r
let s (signature : t) = signature.s
let parity (signature : t) = signature.parity

let components (signature : t) : components =
  { r = signature.r; s = signature.s }

let is_low_s (signature : t) = Z.compare (U256.to_z signature.s) half_order <= 0
let flip = function Even -> Odd | Odd -> Even

let normalize_low_s (signature : t) =
  if is_low_s signature then signature
  else
    ({
       r = signature.r;
       s = U256.sub order_u256 signature.s;
       parity = flip signature.parity;
     }
      : t)

let compact_of_signature (signature : t) =
  U256.to_be_bytes signature.r ^ U256.to_be_bytes signature.s

let of_compact bytes =
  if String.length bytes <> 64 then Error Invalid_compact
  else
    let r = U256.of_be_bytes (String.sub bytes 0 32) |> Result.get_ok in
    let s_bytes = Bytes.of_string (String.sub bytes 32 32) in
    let parity =
      if Char.code (Bytes.get s_bytes 0) land 0x80 = 0 then Even else Odd
    in
    Bytes.set s_bytes 0 (Char.chr (Char.code (Bytes.get s_bytes 0) land 0x7f));
    let s =
      U256.of_be_bytes (Bytes.unsafe_to_string s_bytes) |> Result.get_ok
    in
    match of_r_s ~r ~s ~parity with
    | Error _ -> Error Invalid_compact
    | Ok signature ->
        if is_low_s signature then Ok signature else Error Invalid_compact

let of_bytes bytes =
  if String.length bytes <> 65 then Error (Invalid_length (String.length bytes))
  else
    let r = U256.of_be_bytes (String.sub bytes 0 32) |> Result.get_ok in
    let s = U256.of_be_bytes (String.sub bytes 32 32) |> Result.get_ok in
    let v = Char.code bytes.[64] in
    match v with
    | 0 | 27 -> (
        match of_r_s ~r ~s ~parity:Even with
        | Ok signature -> Ok signature
        | Error _ as error -> error)
    | 1 | 28 -> (
        match of_r_s ~r ~s ~parity:Odd with
        | Ok signature -> Ok signature
        | Error _ as error -> error)
    | _ -> Error (Invalid_v v)

let to_bytes signature =
  let signature = normalize_low_s signature in
  let v = match signature.parity with Even -> 27 | Odd -> 28 in
  U256.to_be_bytes signature.r
  ^ U256.to_be_bytes signature.s
  ^ String.make 1 (Char.chr v)

let to_compact signature =
  let signature = normalize_low_s signature in
  let s_bytes = Bytes.of_string (U256.to_be_bytes signature.s) in
  (match signature.parity with
  | Even -> ()
  | Odd ->
      Bytes.set s_bytes 0 (Char.chr (Char.code (Bytes.get s_bytes 0) lor 0x80)));
  U256.to_be_bytes signature.r ^ Bytes.unsafe_to_string s_bytes

let hex_value = function
  | '0' .. '9' as character -> Char.code character - Char.code '0'
  | 'a' .. 'f' as character -> Char.code character - Char.code 'a' + 10
  | 'A' .. 'F' as character -> Char.code character - Char.code 'A' + 10
  | _ -> -1

let strip_hex_prefix text =
  let length = String.length text in
  if length >= 2 && text.[0] = '0' && (text.[1] = 'x' || text.[1] = 'X') then
    String.sub text 2 (length - 2)
  else text

let decode_secret_key text =
  let body = strip_hex_prefix text in
  if String.length body <> 64 then Error Invalid_secret_key
  else
    let valid =
      String.for_all (fun character -> hex_value character >= 0) body
    in
    if not valid then Error Invalid_secret_key
    else
      let bytes = Bytes.create 32 in
      for index = 0 to 31 do
        let high = hex_value body.[index * 2] in
        let low = hex_value body.[(index * 2) + 1] in
        Bytes.set bytes index (Char.chr ((high * 16) + low))
      done;
      let bytes = Bytes.unsafe_to_string bytes in
      match Secp256k1_internal.secret_key_of_bytes bytes with
      | Ok _ -> Ok bytes
      | Error _ -> Error Invalid_secret_key

let secret_key_of_hex = decode_secret_key

let secret_key_of_bytes bytes =
  match Secp256k1_internal.secret_key_of_bytes bytes with
  | Ok bytes -> Ok bytes
  | Error _ -> Error Invalid_secret_key

let randomize ~seed =
  match Secp256k1_internal.randomize ~seed with
  | Ok () -> Ok ()
  | Error _ -> Error Invalid_seed

let public_key_of_bytes bytes =
  match Secp256k1_internal.public_key_of_bytes bytes with
  | Ok key -> Ok key
  | Error _ -> Error Invalid_public_key

let public_key_to_bytes key = key

let public_key secret_key =
  match Secp256k1_internal.public_key_of_secret secret_key with
  | Ok key -> key
  | Error _ -> assert false

let address_of_public_key key =
  let digest = Hash.to_bytes (Keccak.hash key) in
  Address.of_bytes (String.sub digest 12 20) |> Result.get_ok

let address secret_key = address_of_public_key (public_key secret_key)

let sign secret_key digest =
  match Secp256k1_internal.sign ~secret_key ~digest:(Hash.to_bytes digest) with
  | Error _ -> assert false
  | Ok (bytes, recovery_id) ->
      let r = U256.of_be_bytes (String.sub bytes 0 32) |> Result.get_ok in
      let s = U256.of_be_bytes (String.sub bytes 32 32) |> Result.get_ok in
      let parity = if recovery_id land 1 = 0 then Even else Odd in
      let signature =
        match of_r_s ~r ~s ~parity with
        | Ok signature -> signature
        | Error _ -> assert false
      in
      normalize_low_s signature

let verify public_key digest signature =
  is_low_s signature
  &&
  let compact = compact_of_signature signature in
  Secp256k1_internal.verify
    ~public_key:(public_key_to_bytes public_key)
    ~digest:(Hash.to_bytes digest) ~signature:compact

let recover digest signature =
  let recovery_id = match signature.parity with Even -> 0 | Odd -> 1 in
  match
    Secp256k1_internal.recover
      ~signature:(compact_of_signature signature)
      ~recovery_id ~digest:(Hash.to_bytes digest)
  with
  | Ok key -> Ok key
  | Error _ -> Error Recovery_failed

let recover_address digest signature =
  match recover digest signature with
  | Ok key -> Ok (address_of_public_key key)
  | Error _ as error -> error

let equal (left : t) (right : t) =
  U256.equal left.r right.r && U256.equal left.s right.s
  && left.parity = right.parity

let equal_public_key (left : public_key) (right : public_key) =
  String.equal left right

let pp ppf (signature : t) =
  Format.fprintf ppf "Signature {r = %a; s = %a; parity = %s}" U256.pp
    signature.r U256.pp signature.s
    (match signature.parity with Even -> "Even" | Odd -> "Odd")

let pp_secret_key ppf _ = Format.pp_print_string ppf "<redacted>"

(* Strict DER. A signature is SEQUENCE { INTEGER r, INTEGER s }. Both
   integers are positive and minimally encoded. *)

let der_integer value =
  let bytes = U256.to_be_bytes value in
  let rec strip index =
    if index < 31 && bytes.[index] = '\000' then strip (index + 1) else index
  in
  let first = strip 0 in
  let magnitude = String.sub bytes first (32 - first) in
  let payload =
    if Char.code magnitude.[0] land 0x80 <> 0 then "\000" ^ magnitude
    else magnitude
  in
  "\002" ^ String.make 1 (Char.chr (String.length payload)) ^ payload

let to_der components =
  let payload = der_integer components.r ^ der_integer components.s in
  "\048" ^ String.make 1 (Char.chr (String.length payload)) ^ payload

let der_error = Error Invalid_der

let parse_der_integer text offset limit =
  if offset + 2 > limit || text.[offset] <> '\002' then der_error
  else
    let length = Char.code text.[offset + 1] in
    if length = 0 || length > 33 || length >= 0x80 then der_error
    else
      let start = offset + 2 in
      if start + length > limit then der_error
      else if
        length > 1
        && text.[start] = '\000'
        && Char.code text.[start + 1] land 0x80 = 0
      then der_error
      else if Char.code text.[start] land 0x80 <> 0 then der_error
      else
        let value = ref Z.zero in
        for index = start to start + length - 1 do
          value :=
            Z.add (Z.shift_left !value 8) (Z.of_int (Char.code text.[index]))
        done;
        Ok (!value, start + length)

let of_der text =
  let length = String.length text in
  if length < 8 || length > 72 || text.[0] <> '\048' then der_error
  else
    let payload_length = Char.code text.[1] in
    if payload_length >= 0x80 || 2 + payload_length <> length then der_error
    else
      match parse_der_integer text 2 length with
      | Error _ as error -> error
      | Ok (r, next) -> (
          match parse_der_integer text next length with
          | Error _ as error -> error
          | Ok (s, next) -> (
              if next <> length then der_error
              else
                match (U256.of_z r, U256.of_z s) with
                | Ok r, Ok s ->
                    let components = { r; s } in
                    if validate_r r && validate_r s then Ok components
                    else der_error
                | _ -> der_error))
