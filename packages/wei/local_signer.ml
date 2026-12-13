module Key = Bigarray.Array1

type t = {
  key : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Key.t;
  address : Address.t;
  mutex : Mutex.t;
  mutable disposed : bool;
}

type error = Invalid_secret_key of Signature.error | Invalid_length of int

let pp_error ppf = function
  | Invalid_secret_key error ->
      Format.fprintf ppf "invalid secret key: %a" Signature.pp_error error
  | Invalid_length length ->
      Format.fprintf ppf "expected a 32-byte secret key, got %d bytes" length

let with_lock signer f =
  Mutex.lock signer.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock signer.mutex) f

let create (secret : Signature.secret_key) =
  let key = Signature.secret_key_to_bytes secret in
  let bytes = Key.create Bigarray.char Bigarray.c_layout 32 in
  String.iteri (fun index character -> Key.set bytes index character) key;
  {
    key = bytes;
    address = Signature.address secret;
    mutex = Mutex.create ();
    disposed = false;
  }

let of_secret_key key = create key

let of_bytes bytes =
  if String.length bytes <> 32 then Error (Invalid_length (String.length bytes))
  else
    match Signature.secret_key_of_bytes bytes with
    | Ok key -> Ok (create key)
    | Error error -> Error (Invalid_secret_key error)

let of_hex text =
  match Signature.secret_key_of_hex text with
  | Ok key -> Ok (create key)
  | Error error -> Error (Invalid_secret_key error)

let address signer = signer.address

let copy_key signer =
  let length = Key.dim signer.key in
  let bytes = Bytes.create length in
  for index = 0 to length - 1 do
    Bytes.set bytes index (Key.get signer.key index)
  done;
  bytes

let digest_for_sign payload =
  let preflight =
    match payload with
    | Signer.Transaction unsigned -> (
        match Transaction.validate_for_signing unsigned with
        | Ok () -> Ok ()
        | Error error ->
            Error
              (Error.Signer (Format.asprintf "%a" Transaction.pp_error error)))
    | Signer.Message _ | Signer.Typed_data _ | Signer.Authorization _ -> Ok ()
  in
  match preflight with
  | Error _ as error -> error
  | Ok () -> (
      match Signer.digest payload with
      | digest -> Ok digest
      | exception Invalid_argument message -> Error (Error.Signer message))

let sign signer payload =
  with_lock signer (fun () ->
      if signer.disposed then
        Error (Error.Signer "local signer key has been disposed")
      else
        match digest_for_sign payload with
        | Error _ as error -> error
        | Ok digest ->
            let bytes = copy_key signer in
            let key = Bytes.unsafe_to_string bytes in
            Fun.protect
              ~finally:(fun () ->
                Bytes.fill bytes 0 (Bytes.length bytes) '\000')
              (fun () ->
                match Signature.secret_key_of_bytes key with
                | Error error ->
                    Error
                      (Error.Signer
                         (Format.asprintf "local signer key: %a"
                            Signature.pp_error error))
                | Ok secret -> (
                    match Signature.sign secret digest with
                    | signature -> Ok signature
                    | exception Invalid_argument message ->
                        Error (Error.Signer message))))

let signer signer =
  {
    Signer.address = signer.address;
    sign = (fun payload -> sign signer payload);
  }

let dispose signer =
  with_lock signer (fun () ->
      if not signer.disposed then (
        for index = 0 to Key.dim signer.key - 1 do
          Key.set signer.key index '\000'
        done;
        signer.disposed <- true))

let is_disposed signer = with_lock signer (fun () -> signer.disposed)

let pp ppf signer =
  Format.fprintf ppf "Local_signer {address = %a; key = %s}" Address.pp
    signer.address
    (if signer.disposed then "disposed" else "live")
