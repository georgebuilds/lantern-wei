(** Payload-based signing.

    A signer receives the payload rather than a digest because a hardware wallet
    must display the content, and a KMS adapter can call {!digest} itself. The
    interface is a plain record, so a local key, a keystore, a remote KMS, or a
    test double can implement it without a monad.

    {!digest} is the canonical digest for a payload. It hashes transactions with
    {!Transaction.signing_hash}, authorizations with
    {!Transaction.authorization_hash}, messages with {!Message.hash}, and typed
    data with {!Typed_data.hash_dynamic}. *)

(** A value that a signer can authorize. *)
type payload =
  | Transaction of Transaction.unsigned
      (** An unsigned transaction envelope. *)
  | Message of string  (** An EIP-191 personal message. *)
  | Typed_data of Typed_data.dynamic  (** Parsed EIP-712 typed data. *)
  | Authorization of Transaction.authorization
      (** An EIP-7702 authorization. Its signature field is ignored while
          computing the digest. *)

type t = {
  address : Address.t;  (** The signer's address. *)
  sign : payload -> (Signature.t, Error.t) result;
      (** Sign a payload. The result carries the recovery parity and is low-s
          for transaction payloads. *)
}
(** A signer. The record is public so adapters can be built directly. *)

val digest : payload -> Hash.t
(** [digest payload] is the canonical signing digest.

    Raises [Invalid_argument] when the payload is a transaction or an
    authorization that is structurally invalid and therefore has no signing
    hash. Callers that accept untrusted transaction values should call
    {!Transaction.validate} first. *)

val pp_payload : Format.formatter -> payload -> unit
(** [pp_payload formatter payload] prints a one-line diagnostic summary. It does
    not print a message body or typed-data values. *)
