(** ECDSA signatures on secp256k1.

    Signatures carry the recovery parity, so a signer can be recovered from a
    digest. Signing is deterministic (RFC 6979, through libsecp256k1) and
    produces low-s signatures as required by
    {{:https://eips.ethereum.org/EIPS/eip-2}EIP-2}. *)

(** The y parity of the recovery point. Ethereum encodes this as [v = 27 + p]
    for legacy transactions and as [yParity] in typed transactions. *)
type parity = Even | Odd

type t
(** A recoverable signature. *)

type components = { r : U256.t; s : U256.t }
(** The [r] and [s] scalars, without a recovery parity. DER signatures have no
    parity, so {!of_der} returns this type. *)

type public_key
(** A secp256k1 public key, stored as 64 uncompressed bytes without the [0x04]
    prefix. *)

type secret_key
(** A secp256k1 secret key. Its printer is redacted and it has no JSON encoder.
*)

(** The reason a value was rejected. *)
type error =
  | Invalid_r  (** [r] is zero or not below the curve order. *)
  | Invalid_s  (** [s] is zero or not below the curve order. *)
  | Invalid_compact
      (** An EIP-2098 signature is malformed or has a high [s]. *)
  | Invalid_der  (** A DER signature is malformed. *)
  | Invalid_public_key  (** The public key is not a valid curve point. *)
  | Invalid_secret_key  (** The secret key is not a valid scalar. *)
  | Invalid_seed  (** A context randomization seed is not exactly 32 bytes. *)
  | Invalid_v of int
      (** The [v] byte of a 65-byte signature is not 0, 1, 27, or 28. *)
  | Invalid_length of int  (** A 65-byte signature has the wrong length. *)
  | Recovery_failed  (** The recovery id does not produce a curve point. *)

val of_r_s : r:U256.t -> s:U256.t -> parity:parity -> (t, error) result
(** [of_r_s ~r ~s ~parity] validates both scalars. [s] may be high; use
    {!normalize_low_s} before submitting a signature to Ethereum. *)

val of_components : components -> parity:parity -> (t, error) result
(** [of_components components ~parity] is {!of_r_s} with a record. *)

val r : t -> U256.t
(** [r signature] is the first scalar. *)

val s : t -> U256.t
(** [s signature] is the second scalar. *)

val parity : t -> parity
(** [parity signature] is the recovery parity. *)

val components : t -> components
(** [components signature] is the pair of scalars. *)

val is_low_s : t -> bool
(** [is_low_s signature] is [true] when [s <= n / 2], as EIP-2 requires. *)

val normalize_low_s : t -> t
(** [normalize_low_s signature] replaces a high [s] with [n - s] and flips the
    parity, so recovery still yields the same key. Low signatures are returned
    unchanged. *)

val of_der : string -> (components, error) result
(** [of_der der] parses a strict DER-encoded signature. The result has no
    parity, because DER does not encode one. *)

val to_der : components -> string
(** [to_der components] is the strict DER encoding. *)

val of_bytes : string -> (t, error) result
(** [of_bytes bytes] parses the 65-byte [r || s || v] format used by [eth_sign]
    and [personal_sign].

    [v] must be [0] or [1] (the parity used by typed data and some wallets) or
    [27] or [28] (the legacy convention). Any other value is rejected. A high
    [s] is accepted, because old wallets produced such message signatures and
    EIP-2 applies to transactions. Unlike {!verify}, this function does not
    enforce low [s]. *)

val to_bytes : t -> string
(** [to_bytes signature] is the 65-byte [r || s || v] format with [v = 27] or
    [28]. A high [s] is normalized first and the parity is flipped to match. *)

val of_compact : string -> (t, error) result
(** [of_compact bytes] parses a 64-byte
    {{:https://eips.ethereum.org/EIPS/eip-2098}EIP-2098} compact signature. It
    rejects a high [s]. *)

val to_compact : t -> string
(** [to_compact signature] is the EIP-2098 encoding. A high [s] is normalized
    first, and the parity is flipped to match. *)

val randomize : seed:string -> (unit, error) result
(** [randomize ~seed] creates a fresh per-domain signing context, mixes a
    caller-supplied 32-byte [seed] into its blinding value, and installs it for
    the calling domain. It also records [seed] for domains that create their
    context later.

    Each domain owns its signing context, so concurrent signing in several
    domains never reads one libsecp256k1 context. Call [randomize] once at
    startup, before spawning signer domains, with output from a CSPRNG; or call
    it in each domain. Signatures do not change: the blinding value only shields
    scalar multiplication against side channels. Randomization in one domain
    never mutates a context already held by another domain. *)

val secret_key_of_hex : string -> (secret_key, error) result
(** [secret_key_of_hex text] parses an optional [0x]-prefixed 32-byte key. *)

val secret_key_of_bytes : string -> (secret_key, error) result
(** [secret_key_of_bytes bytes] validates exactly 32 bytes. *)

val secret_key_to_bytes : secret_key -> string
(** [secret_key_to_bytes key] returns the raw 32-byte secret as a fresh string.
    The result is an immutable OCaml value that the library cannot erase. Use it
    only to hand a key to a local signer, a keystore import, or another
    component that must own the key, and prefer a KMS for valuable keys. *)

val public_key_of_bytes : string -> (public_key, error) result
(** [public_key_of_bytes bytes] validates a 64-byte uncompressed public key (the
    [0x04] prefix is optional) or a 33-byte compressed key. *)

val public_key_to_bytes : public_key -> string
(** [public_key_to_bytes key] is the 64-byte form. *)

val public_key : secret_key -> public_key
(** [public_key secret_key] derives the public key. *)

val address : secret_key -> Address.t
(** [address secret_key] derives the Ethereum address. *)

val address_of_public_key : public_key -> Address.t
(** [address_of_public_key public_key] derives the Ethereum address, which is
    the last 20 bytes of the Keccak-256 hash of the 64-byte key. *)

val sign : secret_key -> Hash.t -> t
(** [sign secret_key digest] signs a 32-byte digest. It is deterministic and
    returns a low-s signature. *)

val verify : public_key -> Hash.t -> t -> bool
(** [verify public_key digest signature] checks a signature. High-s signatures
    are rejected, as EIP-2 requires. *)

val recover : Hash.t -> t -> (public_key, error) result
(** [recover digest signature] recovers the public key. Unlike {!verify}, this
    accepts a high [s], because recovery is also used while importing signatures
    whose parity is not yet known. *)

val recover_address : Hash.t -> t -> (Address.t, error) result
(** [recover_address digest signature] recovers the signer address. *)

val equal : t -> t -> bool
(** [equal left right] compares [r], [s], and the recovery parity. *)

val equal_public_key : public_key -> public_key -> bool
(** [equal_public_key left right] compares the 64-byte public keys. Public keys
    are not secret. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter signature] prints the scalars and parity for diagnostics. *)

val pp_secret_key : Format.formatter -> secret_key -> unit
(** [pp_secret_key formatter secret_key] prints a redacted placeholder. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)
