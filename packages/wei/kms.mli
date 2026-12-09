(** Helpers for adapting an external signer, such as a KMS.

    A remote signer usually signs a 32-byte digest and returns a DER-encoded
    ECDSA signature. DER carries [r] and [s] but no recovery parity, so the
    helper tries both parities against the signer's known address. It then
    normalizes a high [s] to low-s, as EIP-2 requires for transactions.

    This module does not open a network connection. A KMS adapter supplies the
    transport and a [sign_der] function; the pure parts that are easy to get
    wrong live here. *)

(** The reason an external signature could not be adapted. *)
type error =
  | Invalid_der of Signature.error
      (** The bytes are not a strict DER ECDSA signature. *)
  | Recovery_failed  (** Neither parity recovers a valid public key. *)
  | Wrong_address of { expected : Address.t; recovered : Address.t }
      (** The signature recovers an address other than the expected one. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val signature_of_der :
  digest:Hash.t ->
  der:string ->
  expected:Address.t ->
  (Signature.t, error) result
(** [signature_of_der ~digest ~der ~expected] parses a strict DER signature,
    tries the two recovery parities, and returns a low-s signature that recovers
    [expected]. A high-s input is normalized; the result has the parity that
    recovery requires.

    [Invalid_der] means the DER or its scalars are malformed. [Wrong_address]
    means one parity recovered a valid key for a different address.
    [Recovery_failed] means neither parity produced a key. *)

val signer :
  address:Address.t ->
  sign_der:(digest:Hash.t -> (string, Error.t) result) ->
  Signer.t
(** [signer ~address ~sign_der] adapts a DER-producing signer to {!Signer.t}.
    For each payload it computes {!Signer.digest}, calls [sign_der ~digest], and
    applies {!signature_of_der} with [address] as the expected signer.

    A [sign_der] error is returned unchanged. A DER or address failure becomes
    [Error (Error.Signer _)]. The caller owns the transport, retries, and
    credential handling. *)
