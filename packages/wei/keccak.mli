(** Keccak-256, the hash function that Ethereum uses.

    This is the original Keccak padding, not the NIST SHA3-256 padding. The
    [digestif] library provides it as `Digestif.KECCAK_256`. *)

val hash : string -> Hash.t
(** [hash message] is the Keccak-256 digest of [message]. *)
