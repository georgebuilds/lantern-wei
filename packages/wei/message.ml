(* EIP-191 personal signing, version 0x45. *)

type error = Signature.error

let pp_error = Signature.pp_error

let prefixed_message message =
  "\x19Ethereum Signed Message:\n"
  ^ string_of_int (String.length message)
  ^ message

let hash message = Keccak.hash (prefixed_message message)
let sign secret_key message = Signature.sign secret_key (hash message)

let recover message signature =
  Signature.recover_address (hash message) signature
