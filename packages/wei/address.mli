(** Twenty-byte Ethereum addresses, including EIP-55 checksums and contract
    address derivation. *)

type t
(** An address is exactly 20 bytes. The constructor is hidden so that an address
    is always well formed. *)

(** The reason an address was rejected. *)
type error =
  | Hex of Hex.error  (** The hexadecimal encoding was malformed. *)
  | Wrong_length of int  (** The value has the wrong number of characters. *)
  | Bad_checksum
      (** A mixed-case address does not match its EIP-55 checksum. *)

val of_string : string -> (t, error) result
(** [of_string text] parses an address, with an optional [0x] prefix.

    All-lowercase and all-uppercase input are accepted without a checksum.
    Mixed-case input is validated as an
    {{:https://eips.ethereum.org/EIPS/eip-55}EIP-55} checksum. *)

val of_bytes : string -> (t, error) result
(** [of_bytes bytes] wraps exactly 20 bytes. *)

val to_checksum : t -> string
(** [to_checksum address] is the EIP-55 mixed-case representation, with the [0x]
    prefix. *)

val to_bytes : t -> string
(** [to_bytes address] is the 20-byte representation. *)

val to_hex : t -> string
(** [to_hex address] is the lowercase representation, with the [0x] prefix. *)

val zero : t
(** The zero address. *)

val equal : t -> t -> bool
(** [equal left right] is [true] when the addresses have the same bytes. *)

val compare : t -> t -> int
(** [compare left right] orders addresses lexicographically by their bytes. *)

val create : sender:t -> nonce:Z.t -> t
(** [create ~sender ~nonce] is the address of a contract deployed by [sender]
    with CREATE. Raises [Invalid_argument] if [nonce] is negative. *)

val create2 : deployer:t -> salt:Hash.t -> init_code_hash:Hash.t -> t
(** [create2 ~deployer ~salt ~init_code_hash] is the address of a contract
    deployed with CREATE2, as defined by
    {{:https://eips.ethereum.org/EIPS/eip-1014}EIP-1014}. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter address] prints the EIP-55 representation. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

module Map : Map.S with type key = t
(** A map keyed by addresses. *)
