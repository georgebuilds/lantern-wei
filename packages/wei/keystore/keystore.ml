open Wei
module Scrypt_kdf = Scrypt
module Pbkdf_kdf = Pbkdf

type prf = Hmac_sha256
type scrypt = { salt : string; n : int; r : int; p : int; dklen : int }
type pbkdf2 = { salt : string; c : int; dklen : int; prf : prf }
type kdf = Scrypt of scrypt | Pbkdf2 of pbkdf2
type cipherparams = { iv : string }

type crypto = {
  ciphertext : string;
  cipherparams : cipherparams;
  kdf : kdf;
  mac : string;
}

type t = {
  version : int;
  id : string option;
  address : Address.t option;
  crypto : crypto;
}

type limits = {
  max_bytes : int;
  max_depth : int;
  max_ciphertext : int;
  max_salt : int;
  max_kdf_memory : int;
  max_scrypt_rp_memory : int;
  max_pbkdf2_iterations : int;
  max_scrypt_p : int;
}

let default_limits =
  {
    max_bytes = 1 lsl 20;
    max_depth = 16;
    max_ciphertext = 1024;
    max_salt = 1024;
    max_kdf_memory = 256 lsl 20;
    max_scrypt_rp_memory = 1 lsl 20;
    max_pbkdf2_iterations = 10_000_000;
    max_scrypt_p = 16;
  }

type error =
  | Invalid_json of string
  | Too_large of { field : string; limit : int; actual : int }
  | Too_deep of int
  | Missing_field of string
  | Wrong_type of { field : string; expected : string }
  | Unsupported_version of int
  | Unsupported_cipher of string
  | Unsupported_kdf of string
  | Unsupported_prf of string
  | Unsupported_kdf_params of { kdf : string; reason : string }
  | Invalid_hex of { field : string; reason : string }
  | Invalid_length of { field : string; expected : int; actual : int }
  | Invalid_parameter of { field : string; reason : string }
  | Wrong_password
  | Address_mismatch of { expected : Address.t; derived : Address.t }
  | Invalid_private_key

let pp_error ppf = function
  | Invalid_json message -> Format.fprintf ppf "invalid JSON: %s" message
  | Too_large { field; limit; actual } ->
      Format.fprintf ppf "%s is %d bytes, above the %d-byte limit" field actual
        limit
  | Too_deep limit ->
      Format.fprintf ppf "JSON nests deeper than the %d-level limit" limit
  | Missing_field field -> Format.fprintf ppf "missing field %s" field
  | Wrong_type { field; expected } ->
      Format.fprintf ppf "%s must be a JSON %s" field expected
  | Unsupported_version version ->
      Format.fprintf ppf "unsupported keystore version %d" version
  | Unsupported_cipher cipher ->
      Format.fprintf ppf "unsupported cipher %s" cipher
  | Unsupported_kdf kdf -> Format.fprintf ppf "unsupported KDF %s" kdf
  | Unsupported_prf prf -> Format.fprintf ppf "unsupported PBKDF2 PRF %s" prf
  | Unsupported_kdf_params { kdf; reason } ->
      Format.fprintf ppf "unsupported %s parameters: %s" kdf reason
  | Invalid_hex { field; reason } ->
      Format.fprintf ppf "%s is not valid hexadecimal: %s" field reason
  | Invalid_length { field; expected; actual } ->
      Format.fprintf ppf "%s must be %d bytes, got %d" field expected actual
  | Invalid_parameter { field; reason } ->
      Format.fprintf ppf "invalid %s: %s" field reason
  | Wrong_password ->
      Format.pp_print_string ppf "wrong password or modified keystore"
  | Address_mismatch { expected; derived } ->
      Format.fprintf ppf
        "stored address %a does not match the derived address %a" Address.pp
        expected Address.pp derived
  | Invalid_private_key ->
      Format.pp_print_string ppf "the decrypted value is not a secret key"

let ( let* ) = Result.bind
let field_path path name = if path = "" then name else path ^ "." ^ name

let strip_hex_prefix text =
  let length = String.length text in
  if length >= 2 && text.[0] = '0' && (text.[1] = 'x' || text.[1] = 'X') then
    String.sub text 2 (length - 2)
  else text

let member_unique path name = function
  | `Assoc fields ->
      let rec collect found = function
        | [] -> Ok found
        | (key, value) :: rest when String.equal key name -> (
            match found with
            | None -> collect (Some value) rest
            | Some _ ->
                Error
                  (Invalid_parameter
                     {
                       field = field_path path name;
                       reason = "duplicate field";
                     }))
        | _ :: rest -> collect found rest
      in
      collect None fields
  | _ -> Error (Wrong_type { field = path; expected = "object" })

let optional path name json =
  let* value = member_unique path name json in
  Ok value

let required path name json =
  let* value = member_unique path name json in
  match value with
  | Some value -> Ok value
  | None -> Error (Missing_field (field_path path name))

let string_field path name json =
  let* value = required path name json in
  match value with
  | `String text -> Ok text
  | _ ->
      Error (Wrong_type { field = field_path path name; expected = "string" })

let int_field path name json =
  let* value = required path name json in
  match value with
  | `Int value -> Ok value
  | `Intlit text -> (
      match int_of_string_opt text with
      | Some value -> Ok value
      | None ->
          Error
            (Invalid_parameter
               {
                 field = field_path path name;
                 reason = "not a representable integer";
               }))
  | _ ->
      Error (Wrong_type { field = field_path path name; expected = "integer" })

let decode_hex field text =
  let text = strip_hex_prefix text in
  if String.length text mod 2 <> 0 then
    Error (Invalid_hex { field; reason = "odd number of digits" })
  else
    match Hex.decode ("0x" ^ text) with
    | Ok bytes -> Ok bytes
    | Error error ->
        Error
          (Invalid_hex
             { field; reason = Format.asprintf "%a" Hex.pp_error error })

let decode_hex_length field expected text =
  let* bytes = decode_hex field text in
  if String.length bytes = expected then Ok bytes
  else Error (Invalid_length { field; expected; actual = String.length bytes })

let decode_address field text =
  let* bytes = decode_hex_length field 20 text in
  match Address.of_bytes bytes with
  | Ok address -> Ok address
  | Error error ->
      Error
        (Invalid_hex
           { field; reason = Format.asprintf "%a" Address.pp_error error })

let decode_salt limits field text =
  let* salt = decode_hex field text in
  if String.length salt = 0 then
    Error (Invalid_parameter { field; reason = "salt must not be empty" })
  else if String.length salt > limits.max_salt then
    Error
      (Too_large { field; limit = limits.max_salt; actual = String.length salt })
  else Ok salt

let decode_ciphertext limits field text =
  let* ciphertext = decode_hex field text in
  if String.length ciphertext = 0 then
    Error (Invalid_parameter { field; reason = "ciphertext must not be empty" })
  else if String.length ciphertext > limits.max_ciphertext then
    Error
      (Too_large
         {
           field;
           limit = limits.max_ciphertext;
           actual = String.length ciphertext;
         })
  else Ok ciphertext

let kdf_name = function Scrypt _ -> "scrypt" | Pbkdf2 _ -> "pbkdf2"

let validate_salt limits field salt =
  if String.length salt = 0 then
    Error (Invalid_parameter { field; reason = "salt must not be empty" })
  else if String.length salt > limits.max_salt then
    Error
      (Too_large { field; limit = limits.max_salt; actual = String.length salt })
  else Ok ()

let validate_scrypt limits (params : scrypt) =
  if params.dklen <> 32 then
    Error
      (Unsupported_kdf_params
         { kdf = "scrypt"; reason = "dklen must be 32 for keystore v3" })
  else if params.n <= 1 || params.n land (params.n - 1) <> 0 then
    Error
      (Unsupported_kdf_params
         { kdf = "scrypt"; reason = "n must be a power of two greater than 1" })
  else if params.r <= 0 then
    Error
      (Unsupported_kdf_params { kdf = "scrypt"; reason = "r must be positive" })
  else if params.p <= 0 then
    Error
      (Unsupported_kdf_params { kdf = "scrypt"; reason = "p must be positive" })
  else if params.p > limits.max_scrypt_p then
    Error
      (Unsupported_kdf_params
         {
           kdf = "scrypt";
           reason =
             Printf.sprintf "p exceeds the limit of %d" limits.max_scrypt_p;
         })
  else
    let memory =
      Z.mul (Z.of_int params.n) (Z.mul (Z.of_int 128) (Z.of_int params.r))
    in
    if Z.compare memory (Z.of_int limits.max_kdf_memory) > 0 then
      Error
        (Unsupported_kdf_params
           {
             kdf = "scrypt";
             reason =
               Printf.sprintf "memory exceeds the limit of %d bytes"
                 limits.max_kdf_memory;
           })
    else
      let rp_memory =
        Z.mul (Z.of_int 128) (Z.mul (Z.of_int params.r) (Z.of_int params.p))
      in
      if Z.compare rp_memory (Z.of_int limits.max_scrypt_rp_memory) > 0 then
        Error
          (Unsupported_kdf_params
             {
               kdf = "scrypt";
               reason =
                 Printf.sprintf "128 * r * p exceeds the limit of %d bytes"
                   limits.max_scrypt_rp_memory;
             })
      else validate_salt limits "kdfparams.salt" params.salt

let validate_pbkdf2 limits (params : pbkdf2) =
  if params.dklen <> 32 then
    Error
      (Unsupported_kdf_params
         { kdf = "pbkdf2"; reason = "dklen must be 32 for keystore v3" })
  else if params.c <= 0 then
    Error
      (Unsupported_kdf_params { kdf = "pbkdf2"; reason = "c must be positive" })
  else if params.c > limits.max_pbkdf2_iterations then
    Error
      (Unsupported_kdf_params
         {
           kdf = "pbkdf2";
           reason =
             Printf.sprintf "c exceeds the limit of %d"
               limits.max_pbkdf2_iterations;
         })
  else validate_salt limits "kdfparams.salt" params.salt

let validate_kdf limits = function
  | Scrypt params -> validate_scrypt limits params
  | Pbkdf2 params -> validate_pbkdf2 limits params

let parse_scrypt limits path json =
  let* n = int_field path "n" json in
  let* r = int_field path "r" json in
  let* p = int_field path "p" json in
  let* dklen = int_field path "dklen" json in
  let* salt_text = string_field path "salt" json in
  let* salt = decode_salt limits (field_path path "salt") salt_text in
  let params = { salt; n; r; p; dklen } in
  let* () = validate_scrypt limits params in
  Ok (Scrypt params)

let parse_pbkdf2 limits path json =
  let* c = int_field path "c" json in
  let* dklen = int_field path "dklen" json in
  let* prf_text = string_field path "prf" json in
  let* prf =
    match String.lowercase_ascii prf_text with
    | "hmac-sha256" -> Ok Hmac_sha256
    | _ -> Error (Unsupported_prf prf_text)
  in
  let* salt_text = string_field path "salt" json in
  let* salt = decode_salt limits (field_path path "salt") salt_text in
  let params = { salt; c; dklen; prf } in
  let* () = validate_pbkdf2 limits params in
  Ok (Pbkdf2 params)

let parse_crypto limits path json =
  let* cipher = string_field path "cipher" json in
  let* () =
    if String.lowercase_ascii cipher = "aes-128-ctr" then Ok ()
    else Error (Unsupported_cipher cipher)
  in
  let* cipherparams_json = required path "cipherparams" json in
  let* iv_text =
    string_field (field_path path "cipherparams") "iv" cipherparams_json
  in
  let* iv = decode_hex_length (field_path path "cipherparams.iv") 16 iv_text in
  let* ciphertext_text = string_field path "ciphertext" json in
  let* ciphertext =
    decode_ciphertext limits (field_path path "ciphertext") ciphertext_text
  in
  let* kdf_text = string_field path "kdf" json in
  let* kdfparams_json = required path "kdfparams" json in
  let* kdf =
    match String.lowercase_ascii kdf_text with
    | "scrypt" ->
        parse_scrypt limits (field_path path "kdfparams") kdfparams_json
    | "pbkdf2" ->
        parse_pbkdf2 limits (field_path path "kdfparams") kdfparams_json
    | kdf -> Error (Unsupported_kdf kdf)
  in
  let* mac_text = string_field path "mac" json in
  let* mac = decode_hex_length (field_path path "mac") 32 mac_text in
  Ok { ciphertext; cipherparams = { iv }; kdf; mac }

let validate_limits limits =
  if
    limits.max_bytes < 0 || limits.max_depth < 0 || limits.max_ciphertext < 0
    || limits.max_salt < 0 || limits.max_kdf_memory < 0
    || limits.max_scrypt_rp_memory < 0
    || limits.max_pbkdf2_iterations < 0
    || limits.max_scrypt_p < 0
  then invalid_arg "Keystore: limits must not be negative"

let optional_address path json =
  match optional path "address" json with
  | Error _ as error -> error
  | Ok None -> Ok None
  | Ok (Some value) -> (
      match value with
      | `String text -> (
          match decode_address (field_path path "address") text with
          | Ok address -> Ok (Some address)
          | Error _ as error -> error)
      | _ ->
          Error
            (Wrong_type
               { field = field_path path "address"; expected = "string" }))

let optional_id path json =
  match optional path "id" json with
  | Error _ as error -> error
  | Ok None -> Ok None
  | Ok (Some (`String value)) -> Ok (Some value)
  | Ok (Some _) ->
      Error (Wrong_type { field = field_path path "id"; expected = "string" })

let crypto_member json =
  match member_unique "" "crypto" json with
  | Error _ as error -> error
  | Ok (Some value) -> Ok value
  | Ok None -> (
      match member_unique "" "Crypto" json with
      | Error _ as error -> error
      | Ok (Some value) -> Ok value
      | Ok None -> Error (Missing_field "crypto"))

let of_string ?(limits = default_limits) text =
  validate_limits limits;
  if String.length text > limits.max_bytes then
    Error
      (Too_large
         {
           field = "keystore";
           limit = limits.max_bytes;
           actual = String.length text;
         })
  else if Json_bounds.exceeds_depth ~max_depth:limits.max_depth text then
    Error (Too_deep limits.max_depth)
  else
    let json =
      try Ok (Yojson.Safe.from_string text)
      with Yojson.Json_error message -> Error (Invalid_json message)
    in
    let* json = json in
    match json with
    | `Assoc _ ->
        let* version = int_field "" "version" json in
        if version <> 3 then Error (Unsupported_version version)
        else
          let* id = optional_id "" json in
          let* address = optional_address "" json in
          let* crypto_json = crypto_member json in
          let* crypto = parse_crypto limits "crypto" crypto_json in
          Ok { version; id; address; crypto }
    | _ -> Error (Wrong_type { field = "keystore"; expected = "object" })

let hex_of_bytes bytes =
  let encoded = Hex.encode bytes in
  String.sub encoded 2 (String.length encoded - 2)

let kdf_json = function
  | Scrypt params ->
      ( "scrypt",
        `Assoc
          [
            ("dklen", `Int params.dklen);
            ("salt", `String (hex_of_bytes params.salt));
            ("n", `Int params.n);
            ("r", `Int params.r);
            ("p", `Int params.p);
          ] )
  | Pbkdf2 params ->
      ( "pbkdf2",
        `Assoc
          [
            ("c", `Int params.c);
            ("dklen", `Int params.dklen);
            ("prf", `String "hmac-sha256");
            ("salt", `String (hex_of_bytes params.salt));
          ] )

let to_string keystore =
  let kdf, kdfparams = kdf_json keystore.crypto.kdf in
  let fields =
    [
      ("version", `Int keystore.version);
      ("id", match keystore.id with Some id -> `String id | None -> `Null);
      ( "address",
        match keystore.address with
        | Some address -> `String (hex_of_bytes (Address.to_bytes address))
        | None -> `Null );
      ( "crypto",
        `Assoc
          [
            ("cipher", `String "aes-128-ctr");
            ( "cipherparams",
              `Assoc
                [
                  ("iv", `String (hex_of_bytes keystore.crypto.cipherparams.iv));
                ] );
            ("ciphertext", `String (hex_of_bytes keystore.crypto.ciphertext));
            ("kdf", `String kdf);
            ("kdfparams", kdfparams);
            ("mac", `String (hex_of_bytes keystore.crypto.mac));
          ] );
    ]
  in
  let fields =
    List.filter
      (fun (_, value) -> match value with `Null -> false | _ -> true)
      fields
  in
  Yojson.Safe.to_string (`Assoc fields)

let derive password = function
  | Scrypt params ->
      Scrypt_kdf.scrypt ~password ~salt:params.salt ~n:params.n ~r:params.r
        ~p:params.p
        ~dk_len:(Int32.of_int params.dklen)
  | Pbkdf2 params ->
      Pbkdf_kdf.pbkdf2 ~prf:`SHA256 ~password ~salt:params.salt ~count:params.c
        ~dk_len:(Int32.of_int params.dklen)

let derive_result password kdf =
  try Ok (derive password kdf) with
  | Failure message ->
      Error (Invalid_parameter { field = "kdf"; reason = message })
  | Invalid_argument message ->
      Error (Invalid_parameter { field = "kdf"; reason = message })

let zero bytes = Bytes.fill bytes 0 (Bytes.length bytes) '\000'

let encrypt ?(limits = default_limits) ?id ~password ~kdf ~iv key =
  validate_limits limits;
  if String.length iv <> 16 then
    Error
      (Invalid_length
         { field = "cipherparams.iv"; expected = 16; actual = String.length iv })
  else
    let* () = validate_kdf limits kdf in
    let* derived = derive_result password kdf in
    let derived_bytes = Bytes.of_string derived in
    Fun.protect
      ~finally:(fun () -> zero derived_bytes)
      (fun () ->
        let aes_key =
          Mirage_crypto.AES.CTR.of_secret (Bytes.sub_string derived_bytes 0 16)
        in
        let ctr = Mirage_crypto.AES.CTR.ctr_of_octets iv in
        let plaintext_bytes =
          Bytes.of_string (Signature.secret_key_to_bytes key)
        in
        let ciphertext =
          Fun.protect
            ~finally:(fun () -> zero plaintext_bytes)
            (fun () ->
              Mirage_crypto.AES.CTR.encrypt ~key:aes_key ~ctr
                (Bytes.unsafe_to_string plaintext_bytes))
        in
        let mac =
          Keccak.hash (Bytes.sub_string derived_bytes 16 16 ^ ciphertext)
          |> Hash.to_bytes
        in
        let address = Signature.address key in
        Ok
          {
            version = 3;
            id;
            address = Some address;
            crypto = { ciphertext; cipherparams = { iv }; kdf; mac };
          })

let decrypt keystore ~password =
  let* derived = derive_result password keystore.crypto.kdf in
  let derived_bytes = Bytes.of_string derived in
  Fun.protect
    ~finally:(fun () -> zero derived_bytes)
    (fun () ->
      let expected_mac =
        Keccak.hash
          (Bytes.sub_string derived_bytes 16 16 ^ keystore.crypto.ciphertext)
        |> Hash.to_bytes
      in
      if not (Eqaf.equal expected_mac keystore.crypto.mac) then
        Error Wrong_password
      else
        let plaintext =
          Bytes.create (String.length keystore.crypto.ciphertext)
        in
        Fun.protect
          ~finally:(fun () -> zero plaintext)
          (fun () ->
            try
              let aes_key =
                Mirage_crypto.AES.CTR.of_secret
                  (Bytes.sub_string derived_bytes 0 16)
              in
              let ctr =
                Mirage_crypto.AES.CTR.ctr_of_octets
                  keystore.crypto.cipherparams.iv
              in
              Mirage_crypto.AES.CTR.decrypt_into ~key:aes_key ~ctr
                keystore.crypto.ciphertext ~src_off:0 plaintext ~dst_off:0
                (Bytes.length plaintext);
              if Bytes.length plaintext <> 32 then Error Invalid_private_key
              else
                match
                  Local_signer.of_bytes (Bytes.unsafe_to_string plaintext)
                with
                | Error _ -> Error Invalid_private_key
                | Ok signer -> (
                    match keystore.address with
                    | Some expected
                      when not
                             (Address.equal expected
                                (Local_signer.address signer)) ->
                        let derived = Local_signer.address signer in
                        Local_signer.dispose signer;
                        Error (Address_mismatch { expected; derived })
                    | _ -> Ok signer)
            with Invalid_argument message ->
              Error
                (Invalid_parameter { field = "ciphertext"; reason = message })))

let version keystore = keystore.version
let id keystore = keystore.id
let address keystore = keystore.address
let crypto keystore = keystore.crypto

let scrypt_params ?(n = 262144) ?(r = 8) ?(p = 1) ?(dklen = 32) ~salt () =
  Scrypt { salt; n; r; p; dklen }

let pbkdf2_params ?(c = 262144) ?(dklen = 32) ?(prf = Hmac_sha256) ~salt () =
  Pbkdf2 { salt; c; dklen; prf }
