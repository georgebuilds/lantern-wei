(** A local secp256k1 key signer.

    The key is copied into a Bigarray and overwritten by {!dispose}. Erasure is
    best effort: libsecp256k1 and the OCaml runtime can copy the key during a
    call, and the copies are outside the library's control. Use a KMS or a
    hardware wallet for valuable keys.

    Signing is deterministic (RFC 6979), which libsecp256k1 uses by default. The
    library never draws entropy, so no random source is involved.

    A signer is safe to read from several domains. {!sign} and {!dispose} take a
    mutex, so a key is never read while {!dispose} overwrites it. A signer that
    has been disposed returns an error instead of signing. *)

type t
(** A local signer. Its printer is redacted. *)

(** The reason a local signer could not be created. *)
type error =
  | Invalid_secret_key of Signature.error
      (** The bytes are not a valid secp256k1 secret key. *)
  | Invalid_length of int  (** A raw key is not exactly 32 bytes. *)

val of_secret_key : Signature.secret_key -> t
(** [of_secret_key key] copies [key] into a Bigarray and derives its address.
    The input value is an immutable OCaml string and remains outside the
    signer's control. *)

val of_bytes : string -> (t, error) result
(** [of_bytes bytes] validates exactly 32 bytes and copies them into a Bigarray.
*)

val of_hex : string -> (t, error) result
(** [of_hex text] parses an optional [0x]-prefixed 32-byte key and copies it
    into a Bigarray. *)

val address : t -> Address.t
(** [address signer] is the signer's Ethereum address. It remains available
    after {!dispose}. *)

val signer : t -> Signer.t
(** [signer local] is the {!Signer.t} view of [local]. The record holds [local];
    disposing the local signer makes later signatures fail. *)

val sign : t -> Signer.payload -> (Signature.t, Error.t) result
(** [sign local payload] signs [payload] with the local key. It returns
    [Error (Error.Signer _)] after {!dispose}, when the payload has no signing
    hash, or when the binding rejects the key. *)

val dispose : t -> unit
(** [dispose local] overwrites the Bigarray that holds the key and marks the
    signer unusable. Disposing twice is safe. Copies made by the runtime,
    libsecp256k1, or the caller are not reached. *)

val is_disposed : t -> bool
(** [is_disposed local] is [true] after {!dispose}. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter local] prints the address and whether the key is disposed. It
    never prints key bytes. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)
