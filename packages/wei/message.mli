(** EIP-191 personal message signing, version [0x45].

    The signed payload is
    ["\x19Ethereum Signed Message:\n" ^ decimal byte length ^ message]. The
    length is the number of bytes, not characters, so a UTF-8 message hashes
    over its encoded bytes. *)

type error = Signature.error
(** The reason a signature was rejected. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val prefixed_message : string -> string
(** [prefixed_message message] is the exact EIP-191 payload. It is useful for
    debugging and for SIWE, which hashes this encoding. *)

val hash : string -> Hash.t
(** [hash message] is Keccak-256 of the prefixed payload. *)

val sign : Signature.secret_key -> string -> Signature.t
(** [sign secret_key message] signs the prefixed digest. *)

val recover : string -> Signature.t -> (Address.t, error) result
(** [recover message signature] recovers the signer of the prefixed digest. *)
