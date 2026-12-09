(** EIP-1271 smart-account signature verification. *)

open Wei

val verify :
  Provider.t ->
  address:Address.t ->
  digest:Hash.t ->
  signature:string ->
  (bool, Error.t) result
(** [verify provider ~address ~digest ~signature] calls
    [isValidSignature(bytes32,bytes)] on [address] with [digest] and the raw
    [signature] bytes.

    The call data starts with the raw four-byte selector [0x1626ba7e]. It
    returns [Ok true] only when the contract returns exactly the 32-byte value
    that is the EIP-1271 magic value [0x1626ba7e] followed by 28 zero bytes. A
    revert, a shorter or longer return value, and any other value are
    [Ok false]. A transport or decode failure is [Error]. This function does not
    try secp256k1 recovery first; callers should do that and use this function
    only for a contract wallet or a recovery mismatch. *)
