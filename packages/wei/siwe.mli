(** Sign-In with Ethereum messages, EIP-4361.

    This module formats, parses, hashes, signs, and verifies EIP-4361 messages.
    It does not manage sessions, nonces, clocks, or HTTP; those belong to the
    Camavel overlay in M6.

    Parsing is strict about the EIP-4361 shape: the field order, the blank
    lines, the EIP-55 checksummed address, version [1], the decimal chain id, an
    alphanumeric nonce of at least eight characters, RFC 3339 timestamps, and
    absolute URIs. Rejecting non-canonical text matters because the signature
    covers the exact bytes; silently normalizing a message would verify a
    different message than the user signed. *)

type t
(** A parsed or constructed SIWE message. *)

(** The reason a message or signature was rejected. *)
type error =
  | Too_large  (** The message exceeds [limits.max_bytes]. *)
  | Too_many_resources  (** More resources than the limit. *)
  | Invalid_scheme  (** The optional scheme is not an RFC 3986 scheme. *)
  | Invalid_domain  (** The domain is not a valid authority. *)
  | Invalid_address  (** The address is not the EIP-55 checksummed form. *)
  | Invalid_statement  (** The statement contains a control character. *)
  | Invalid_uri  (** A URI is not absolute. *)
  | Invalid_version  (** The version is not [1]. *)
  | Invalid_chain_id  (** The chain id is not a positive decimal. *)
  | Invalid_nonce  (** The nonce is not eight or more alphanumerics. *)
  | Invalid_timestamp of string  (** A timestamp is not RFC 3339. *)
  | Invalid_request_id  (** The request id contains whitespace or controls. *)
  | Missing_field of string  (** A required field is absent. *)
  | Invalid_first_line  (** The first line or blank-line shape is wrong. *)
  | Unexpected_line of int  (** A line is not part of the message. *)
  | Duplicate_field of string  (** An optional field appears twice. *)
  | Out_of_order of string  (** An optional field is out of order. *)
  | Signature of Signature.error  (** Recovery failed. *)
  | Wrong_signer of Address.t  (** The signature is by another account. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

type limits = {
  max_bytes : int;  (** Maximum message size. The default is 64 KiB. *)
  max_resources : int;  (** Maximum resources. The default is 32. *)
  max_nonce_length : int;  (** Maximum nonce length. The default is 128. *)
}
(** Parser limits. *)

val default_limits : limits
(** The default limits. *)

val make :
  ?scheme:string ->
  domain:string ->
  address:Address.t ->
  ?statement:string ->
  uri:string ->
  chain_id:U256.t ->
  nonce:string ->
  issued_at:string ->
  ?expiration_time:string ->
  ?not_before:string ->
  ?request_id:string ->
  ?resources:string list ->
  unit ->
  (t, error) result
(** [make ... ()] validates and constructs a message. The version is always [1].
    An empty statement is treated as absent. Timestamps are kept exactly as
    supplied after RFC 3339 validation, so formatting and hashing preserve them.
*)

val to_string : t -> string
(** [to_string message] is the exact EIP-4361 text. *)

val parse : ?limits:limits -> string -> (t, error) result
(** [parse ?limits text] parses an EIP-4361 message. The text must be canonical:
    a trailing newline, a CR, a missing blank line, a lowercase address, a
    duplicate optional field, or an out-of-order optional field is rejected. A
    duplicated optional field reports {!Duplicate_field}; a new field that
    appears before an earlier one reports {!Out_of_order}. *)

val equal : t -> t -> bool
(** Structural equality of every message field. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter message] prints the exact EIP-4361 text. *)

val hash : t -> Hash.t
(** [hash message] is the EIP-191 digest of {!to_string}. *)

val sign : Signature.secret_key -> t -> Signature.t
(** [sign secret_key message] signs the EIP-191 digest. *)

val verify : t -> Signature.t -> (unit, error) result
(** [verify message signature] checks that the signature recovers to the message
    address. It does not check the nonce, the time window, the domain, or the
    chain id against a server; the caller does that. *)

val valid_nonce : ?max_length:int -> string -> bool
(** [valid_nonce ?max_length nonce] is [true] for an alphanumeric nonce of at
    least eight characters and at most [max_length] (default 128). *)

val scheme : t -> string option
(** [scheme message] is the optional URI scheme. *)

val domain : t -> string
(** [domain message] is the RFC 3986 authority that requests the signature. *)

val address : t -> Address.t
(** [address message] is the Ethereum account. *)

val statement : t -> string option
(** [statement message] is the optional human-readable statement. *)

val uri : t -> string
(** [uri message] is the URI the signer is signing in to. *)

val version : t -> string
(** [version message] is always ["1"]. *)

val chain_id : t -> U256.t
(** [chain_id message] is the requested chain. *)

val nonce : t -> string
(** [nonce message] is the single-use nonce. *)

val issued_at : t -> string
(** [issued_at message] is the RFC 3339 issue time. *)

val expiration_time : t -> string option
(** [expiration_time message] is the optional expiration time. *)

val not_before : t -> string option
(** [not_before message] is the optional earliest valid time. *)

val request_id : t -> string option
(** [request_id message] is the optional request identifier. *)

val resources : t -> string list
(** [resources message] is the optional resource list. *)
