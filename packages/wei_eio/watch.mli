open Wei

(** Polling block and log watchers.

    Polling is the foundation and WebSocket is an optimization. A correct
    consumer needs a backfill after a reconnect anyway, so the watcher keeps a
    bounded history and checks parent hashes to detect reorganizations.

    [~websocket] adds a reconnecting [eth_subscribe] connection. Notifications
    wake the polling loop, so delivery is faster without changing the
    canonical-chain rules. Every reconnect backfills through the same polling
    path and deduplicates the overlap.

    A watcher runs in a fiber on [sw] and returns immediately. Cancel the switch
    to stop it. A provider error is retried on the next poll; the watcher never
    silently stops. *)

type backoff = {
  initial_delay_s : float;
  max_delay_s : float;
  jitter_s : float;
}
(** Reconnect delays for a WebSocket subscription. *)

val default_backoff : backoff
(** [0.5 s, 30 s, 0.25 s]. *)

type websocket
(** A validated WebSocket endpoint for {!blocks} and {!logs}. *)

val websocket :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?https:Transport.https ->
  ?headers:(string * string) list ->
  ?timeout_s:float ->
  ?max_message_bytes:int ->
  ?backoff:backoff ->
  Uri.t ->
  websocket
(** [websocket ~net ~clock uri] builds a subscription endpoint.

    The URI must be [ws] or [wss]. A [wss] URI with an IP-literal host is
    rejected, because the TLS certificate cannot be verified against an IP
    address. The connection reuses {!Transport.default_https} unless [https] is
    given. [backoff] controls reconnects. The function raises [Invalid_argument]
    for an invalid URI or backoff. *)

val blocks :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?poll_interval_s:float ->
  ?reorg_depth:int ->
  ?from:Z.t ->
  ?websocket:websocket ->
  Provider.t ->
  (Block.header -> unit) ->
  unit
(** [blocks ~sw ~clock ?poll_interval_s ?reorg_depth ?from ?websocket provider
     f] calls [f] for every canonical header from [from] onward.

    Without [from], the watcher starts at the block after the current head, so
    it reports new blocks only. If the initial head lookup fails, it is retried
    at the poll interval before emitting headers. With [from], it walks forward
    from that number and emits each header.

    When a parent hash does not match the previous header, the watcher rewinds
    to the last common block in its [reorg_depth] history and emits the
    replacement headers again. A consumer that needs to react to a reorg must
    compare block hashes or run {!logs}, which has explicit {!Wei.Log.change}
    events. A reorg deeper than [reorg_depth] restarts from
    [head - reorg_depth].

    With [websocket], a [newHeads] subscription wakes the poller early. The
    polling path still decides which headers are canonical. *)

val logs :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?poll_interval_s:float ->
  ?reorg_depth:int ->
  ?max_blocks_per_poll:int ->
  ?websocket:websocket ->
  Provider.t ->
  Log.filter ->
  (Log.change -> unit) ->
  unit
(** [logs ~sw ~clock ?poll_interval_s ?reorg_depth ?max_blocks_per_poll
     ?websocket provider filter f] calls [f] with [Log.Added] for new logs and
    [Log.Removed] for logs orphaned by a reorg.

    [filter.from_block] selects the first block. [None] and [Latest] start at
    the current head; [Earliest] starts at zero; [Safe] and [Finalized] resolve
    the tag to a number. [filter.to_block] is an optional stop; [None] and
    [Latest] follow the head. If resolving the initial head or a [Safe] or
    [Finalized] start or stop fails, the lookup is retried at the poll interval
    before processing logs. [filter.block_hash] is rejected because a single
    block is not a stream.

    [reorg_depth] defaults to 64 blocks and [max_blocks_per_poll] to 100. A
    range is split across polls so a long backfill does not allocate one huge
    request. A maximum of 0 is rejected.

    With [websocket], a [logs] subscription wakes the poller early. A reconnect
    backfills from the last seen block, and an overlap with an already emitted
    log is suppressed. [Log.Removed] is still emitted from the polling watcher's
    parent-hash check, not from the subscription. *)
