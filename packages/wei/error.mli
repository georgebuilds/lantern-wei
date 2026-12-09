(** Errors shared by the pure RPC codecs and the Eio transport.

    A transport error names the endpoint by a caller-supplied label instead of a
    URL, because RPC URLs often contain API keys. *)

(** The reason a transport could not complete a request. *)
type transport_reason =
  | Timeout  (** The request exceeded its deadline. *)
  | Connection of string  (** The connection failed before a response. *)
  | Tls of string  (** The TLS handshake or certificate check failed. *)
  | Http_status of { status : int; retry_after_s : float option }
      (** The server answered with a non-success status. [retry_after_s] is the
          parsed [Retry-After] header, in seconds, when it was a number. *)
  | Oversized_response of { limit : int }
      (** The response exceeded the configured byte limit. *)
  | Malformed_response of string
      (** The response was not a JSON-RPC document, or had the wrong shape. *)
  | No_endpoints  (** A fallback transport has no endpoints. *)

type transport = {
  endpoint : string;
      (** A caller-supplied label, never a URL. It should identify the endpoint
          without revealing credentials. *)
  reason : transport_reason;
}
(** One transport failure, attributed to an endpoint. *)

type rpc = { code : int; message : string; data : string option }
(** A JSON-RPC error object. [data] is the raw hexadecimal data when present. *)

type revert = Abi.revert =
  | Reason of string  (** [Error(string)]. *)
  | Panic of U256.t  (** [Panic(uint256)]. *)
  | Custom of { selector : string; data : string }
      (** A custom error, or a malformed standard error. *)
  | Empty  (** No revert data. *)

type t =
  | Transport of transport
  | Rpc of rpc
  | Reverted of revert
  | Decode of { method_ : string; reason : string }
  | Encode of { method_ : string; reason : string }
  | Signer of string

val is_retryable : t -> bool
(** [is_retryable error] is [true] for timeouts, connection failures, HTTP 408,
    429, and 5xx, and JSON-RPC rate-limit errors. A revert, a decode failure,
    and a signer failure are answers, not transient faults, and are not
    retryable. *)

val pp_transport_reason : Format.formatter -> transport_reason -> unit
(** [pp_transport_reason formatter reason] prints a human-readable reason. It
    never prints a URL. *)

val pp_transport : Format.formatter -> transport -> unit
(** [pp_transport formatter error] prints the endpoint label and the reason. *)

val pp_rpc : Format.formatter -> rpc -> unit
(** [pp_rpc formatter error] prints the JSON-RPC code, message, and data. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter error] prints a diagnostic form. *)
