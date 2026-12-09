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
  | Too_large
  | Too_many_resources
  | Invalid_scheme
  | Invalid_domain
  | Invalid_address
  | Invalid_statement
  | Invalid_uri
  | Invalid_version
  | Invalid_chain_id
  | Invalid_nonce
  | Invalid_timestamp of string
  | Invalid_request_id
  | Missing_field of string
  | Invalid_first_line
  | Unexpected_line of int
  | Duplicate_field of string
  | Out_of_order of string
  | Signature of Signature.error
  | Wrong_signer of Address.t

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
    a trailing newline, a CR, a missing blank line, a lowercase address, or an
    out-of-order optional field is rejected. *)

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
