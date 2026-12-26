(** EIP-4361 challenge verification for a server session.

    This module checks the message fields against values that the server
    expects, checks the time window, and verifies the signature. It does not
    store nonces, read a clock, or know about HTTP; the caller supplies the
    pending nonce time, the current time, and an optional EIP-1271 checker.

    Ordinary key recovery is always tried first. When recovery does not yield
    the message address, the optional [eip1271] callback is called with the raw
    signature bytes. A contract wallet needs that callback; without it a
    recovery mismatch is {!Invalid_signature}. *)

open Wei

(** {1 Expectation and errors} *)

type expectation = {
  domain : string;  (** The expected EIP-4361 authority. *)
  uri : string;  (** The expected absolute URI. *)
  chain_id : U256.t;  (** The expected chain id. *)
  nonce : string;  (** The pending single-use nonce. *)
  issued_after : float;
      (** The Unix time at which the nonce was issued. A message whose
          [Issued At] predates this by more than [skew_s] is stale. *)
  now : float;  (** The current Unix time. *)
  skew_s : float;  (** The allowed clock skew in seconds. *)
}

(** The reason a challenge was rejected. *)
type error =
  | Domain_mismatch of { expected : string; actual : string }
      (** The message domain is not the expected authority. *)
  | Scheme_mismatch of { expected : string; actual : string }
      (** The message scheme is not the expected URI scheme. *)
  | Uri_mismatch of { expected : string; actual : string }
      (** The message URI is not the expected URI. *)
  | Chain_mismatch of { expected : string; actual : string }
      (** The message chain id is not the expected chain. *)
  | Nonce_mismatch  (** The message nonce is not the pending nonce. *)
  | Issued_in_future  (** The issue time is after the current time plus skew. *)
  | Expired_message  (** The expiration time has passed. *)
  | Not_yet_valid  (** The not-before time is still in the future. *)
  | Stale_message  (** The message predates the nonce issue time. *)
  | Invalid_signature  (** Recovery did not yield the message address. *)
  | Signature_check_failed of Error.t
      (** The EIP-1271 callback failed with a provider or decode error. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val error_to_string : error -> string

val error_code : error -> string
(** [error_code] is a stable lowercase code for an API response. *)

(** {1 Verification} *)

val verify :
  ?eip1271:
    (address:Address.t ->
    digest:Hash.t ->
    signature:string ->
    (bool, Error.t) result) ->
  Siwe.t ->
  signature:string ->
  expectation ->
  (unit, error) result
(** [verify ?eip1271 message ~signature expectation] checks the domain, scheme,
    URI, chain id, nonce, and time window, then the signature.

    The expected scheme is derived from [expectation.uri] (defaulting to
    ["https"] when no scheme is present), and a message without an explicit
    first-line scheme defaults to ["https"] as EIP-4361 specifies.

    [signature] is hexadecimal with an optional [0x] prefix. A 65-byte
    [r || s || v] signature or a 64-byte EIP-2098 compact signature is tried by
    recovery. When that does not recover to {!Wei.Siwe.address}, [eip1271] is
    called with the decoded bytes; use {!Eip1271.verify} for a provider-backed
    contract-wallet check. *)
