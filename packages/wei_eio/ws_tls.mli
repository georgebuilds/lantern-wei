(** Shared TLS setup for the HTTP transport and the WebSocket client.

    The WebSocket client and [Transport.http] must validate certificates the
    same way. This private module is the single place where the process CSPRNG,
    the system trust anchors, and the TLS flow wrapper live. *)

val ensure_rng : unit -> unit
(** [ensure_rng ()] installs the process CSPRNG only when no generator is
    present. An application that already installed its own generator keeps it.
*)

val default_client : unit -> (Tls.Config.client, string) result
(** [default_client ()] loads the system trust anchors and builds a TLS client
    configuration. It calls {!ensure_rng} on success. *)

val tls_host : Uri.t -> ([ `host ] Domain_name.t, string) result
(** [tls_host uri] validates that [uri] carries a DNS hostname suitable for TLS
    certificate verification, rejecting IP literals and hosts that
    [Domain_name.host] cannot verify. *)

val client_of_flow :
  Tls.Config.client ->
  Uri.t ->
  [> Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  Tls_eio.t
(** [client_of_flow config uri flow] performs a client-side TLS handshake. The
    host name for certificate validation comes from {!tls_host}; raises
    [Invalid_argument] if [uri] does not carry a verifiable DNS hostname. *)

val is_ip_literal : string -> bool
(** [is_ip_literal host] is [true] for an IPv4 literal or a string containing a
    colon, which covers an IPv6 literal. *)

val uri_ip_literal : Uri.t -> string option
(** [uri_ip_literal uri] is the IP literal host in [uri], including the
    bracketed IPv6 form that [uri] 4.0.0 leaves in the path. *)
