(** Reconnecting WebSocket subscriptions.

    This module is private to [wei_eio]. It owns the connection lifetime, the
    exponential backoff, and the JSON-RPC subscription handshake. It does not
    emit ledger events: it only wakes the polling watcher, which remains the
    source of truth for canonical blocks and logs. *)

type backoff = {
  initial_delay_s : float;
  max_delay_s : float;
  jitter_s : float;
}
(** Reconnect delays. The delay before attempt [n] is
    [min (initial_delay_s * 2^(n-1)) max_delay_s] plus up to [jitter_s]. *)

val default_backoff : backoff
(** [0.5 s, 30 s, 0.25 s]. *)

type websocket
(** A validated WebSocket endpoint and its reconnect policy. *)

val websocket :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?https:Tls.Config.client ->
  ?headers:(string * string) list ->
  ?timeout_s:float ->
  ?max_message_bytes:int ->
  ?backoff:backoff ->
  Uri.t ->
  websocket
(** [websocket ~net ~clock uri] captures an endpoint. It raises
    [Invalid_argument] for a URI that the WebSocket client rejects, including a
    [wss] URI with an IP-literal host. *)

val run :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  websocket ->
  Wei.Subscription.kind ->
  notify:(unit -> unit) ->
  reconnects:int Atomic.t ->
  unit
(** [run ~sw ~clock endpoint kind ~notify ~reconnects] starts a fiber on [sw]
    that maintains one subscription. It calls [notify] for every matching
    notification and after every reconnect. [reconnects] is incremented when a
    connection is re-established after a previous successful subscription, so
    the polling watcher can backfill from the last seen block and deduplicate
    the overlap.

    A connection failure or premature disconnect is retried with exponential
    backoff and jitter; the attempt counter resets once a subscribed connection
    has stayed healthy for at least [max_delay_s]. The fiber never stops on a
    transport error; cancelling [sw] stops it. On a graceful stop it sends
    [eth_unsubscribe] and a close frame before closing the socket. *)
