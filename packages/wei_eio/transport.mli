module Error = Wei.Error

(** HTTP transports for Ethereum JSON-RPC.

    A transport moves request bytes to response bytes. It has no knowledge of
    JSON-RPC methods, so it can be mocked with {!of_fun} and combined with
    {!fallback} and {!retry} without a network.

    The HTTP transport uses [cohttp-eio] with [tls-eio] and the system
    certificate store. Errors name the endpoint with a caller-supplied label,
    never a URL, because RPC URLs often contain API keys. *)

type t
(** A transport. It is safe to share between fibers; each call opens its own
    connection. *)

type https = Tls.Config.client
(** A TLS client configuration. Build one with {!default_https}. *)

val default_https : unit -> (https, string) result
(** [default_https ()] loads the system trust anchors and builds a client
    configuration. It initializes the process CSPRNG for TLS if none is
    installed. *)

val http :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?https:https ->
  ?headers:(string * string) list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  ?name:string ->
  Uri.t ->
  t
(** [http ~net ~clock uri] is a POST transport for [uri].

    - [https] defaults to {!default_https}; when the scheme is [https] and the
      configuration cannot be built, every request fails with a TLS error.
    - [headers] are added to the JSON content type and accept headers.
    - [timeout_s] bounds each attempt. The default is no timeout.
    - [max_response_bytes] bounds the response body. The default is 16 MiB.
    - [name] labels errors. The default is the URI host, never the path or
      query.

    Raises [Invalid_argument] for a URI that is not an absolute [http] or
    [https] URI, and for an [https] URI whose host is an IP literal. Use a DNS
    hostname so the TLS certificate can be verified. *)

val of_fun :
  name:string -> (string -> (string, Error.transport_reason) result) -> t
(** [of_fun ~name send] is a transport backed by [send]. [name] labels errors.
    [send] must not raise; a raised exception is a programming error. This is
    the injection point for mocks and for another HTTP stack. *)

val name : t -> string
(** [name transport] is the endpoint label used in errors. *)

val endpoints : t -> t list
(** [endpoints transport] is the list of underlying endpoints. A retry wrapper
    is transparent and a fallback is flattened, so a provider can check every
    endpoint's chain id at startup. *)

val send : t -> string -> (string, Error.transport) result
(** [send transport request] posts the request body and returns the response
    body. It must be called from an Eio context for an HTTP transport. *)

type policy = {
  max_attempts : int;  (** Includes the first attempt. The default is 3. *)
  base_delay_s : float;  (** The first delay. The default is 0.1 s. *)
  max_delay_s : float;  (** The delay cap. The default is 2.0 s. *)
  jitter_s : float;  (** The maximum added jitter. The default is 0.05 s. *)
}
(** A retry policy. *)

val default_policy : policy
(** The default retry policy. *)

val default_max_retry_after_s : float
(** The default cap on a server-supplied numeric [Retry-After] wait ([60.0] s).
*)

val retry :
  clock:_ Eio.Time.clock -> ?policy:policy -> ?max_retry_after_s:float -> t -> t
(** [retry ~clock ?policy ?max_retry_after_s transport] retries a transport
    error when {!Error.is_retryable} says it is transient. Delays grow
    exponentially and add deterministic jitter derived from the endpoint name
    and attempt, so tests are reproducible. An [Http_status] with a finite
    non-negative numeric [Retry-After] waits at least that long, capped at
    [max_retry_after_s] (which defaults to the larger of
    {!default_max_retry_after_s} and [policy.max_delay_s]). Non-finite
    [Retry-After] values are ignored. Raises [Invalid_argument] for a policy
    with fewer than one attempt or a negative or non-finite delay. *)

val fallback : ?rank:bool -> t list -> t
(** [fallback transports] tries each transport in order and returns the first
    response. It moves to the next endpoint only on a transport error; a
    JSON-RPC error is an answer and never triggers a fallback.

    With [rank] (the default), an endpoint that fails is moved to the end of the
    list, so the next request tries a healthy endpoint first. [rank:false] keeps
    the configured order. An empty list fails with [No_endpoints]. *)
