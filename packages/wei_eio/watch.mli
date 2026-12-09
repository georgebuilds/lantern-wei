open Wei

(** Polling block and log watchers.

    Polling is the foundation and WebSocket is an optimization. A correct
    consumer needs a backfill after a reconnect anyway, so the watcher keeps a
    bounded history and checks parent hashes to detect reorganizations.

    A watcher runs in a fiber on [sw] and returns immediately. Cancel the switch
    to stop it. A provider error is retried on the next poll; the watcher never
    silently stops. *)

val blocks :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?poll_interval_s:float ->
  ?reorg_depth:int ->
  ?from:Z.t ->
  Provider.t ->
  (Block.header -> unit) ->
  unit
(** [blocks ~sw ~clock ?poll_interval_s ?reorg_depth ?from provider f] calls [f]
    for every canonical header from [from] onward.

    Without [from], the watcher starts at the block after the current head, so
    it reports new blocks only. With [from], it walks forward from that number
    and emits each header.

    When a parent hash does not match the previous header, the watcher rewinds
    to the last common block in its [reorg_depth] history and emits the
    replacement headers again. A consumer that needs to react to a reorg must
    compare block hashes or run {!logs}, which has explicit {!Wei.Log.change}
    events. A reorg deeper than [reorg_depth] restarts from
    [head - reorg_depth]. *)

val logs :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?poll_interval_s:float ->
  ?reorg_depth:int ->
  ?max_blocks_per_poll:int ->
  Provider.t ->
  Log.filter ->
  (Log.change -> unit) ->
  unit
(** [logs ~sw ~clock ?poll_interval_s ?reorg_depth ?max_blocks_per_poll provider
     filter f] calls [f] with [Log.Added] for new logs and [Log.Removed] for
    logs orphaned by a reorg.

    [filter.from_block] selects the first block. [None] and [Latest] start at
    the current head; [Earliest] starts at zero; [Safe] and [Finalized] resolve
    the tag to a number. [filter.to_block] is an optional stop; [None] and
    [Latest] follow the head. [filter.block_hash] is rejected because a single
    block is not a stream.

    [reorg_depth] defaults to 64 blocks and [max_blocks_per_poll] to 100. A
    range is split across polls so a long backfill does not allocate one huge
    request. A maximum of 0 is rejected. *)
