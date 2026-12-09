(** Reorg-aware event indexer for Camavel.

    One cursor row per named indexer and contract stores the last fully
    processed block number and hash. A job fetches a bounded range of logs,
    calls the application's [on_event] inside a transaction, and moves the
    cursor in that same transaction. Repeating a job therefore applies each
    event once.

    A cursor hash that no longer matches the canonical block is a
    reorganization. The indexer walks the orphaned chain backwards to the last
    common block, calls [on_revert] for each orphaned block in descending order,
    and reprocesses the new blocks. Finalized blocks are the default target;
    [`Latest] opts into the reorg path.

    The application copies one migration for PostgreSQL and one for SQLite from
    [overlays/wei_camavel/migrations]. *)

(** {1 Event modules} *)

module type EVENT = sig
  type t

  val filter : unit -> Wei.Log.filter
  (** The event's topic filter. The indexer replaces the address and block
      range. *)

  val decode : Wei.Log.t -> (t, Wei.Event.error) result
end

(** {1 Types} *)

type finality = [ `Finalized | `Latest ]
(** The block tag that bounds indexing. [`Finalized] is the default. *)

type reverted = { block_number : int64; block_hash : Wei.Hash.t }
(** One block removed by a reorganization. *)

type t
(** A configured indexer. *)

(** {1 Construction} *)

val make :
  ?start_block:int64 ->
  ?range:int ->
  ?poll_interval_s:int ->
  ?finality:finality ->
  ?queue:string ->
  name:string ->
  provider:Wei_eio.Provider.t ->
  contract:Wei.Contract.t ->
  event:(module EVENT with type t = 'event) ->
  on_event:(Camavel_db.Tx.t -> Wei.Log.t -> 'event -> unit) ->
  on_revert:(Camavel_db.Tx.t -> reverted -> unit) ->
  unit ->
  t
(** [make ~name ~provider ~contract ~event ~on_event ~on_revert ()] builds an
    indexer.

    [name] identifies the indexer, its job, and its cursor row. It must match
    [^[a-z0-9][a-z0-9._:-]{0,127}$]. [start_block] defaults to [0]. [range] is
    the maximum number of blocks in one job and defaults to [1_000].
    [poll_interval_s] defaults to [12] and is used for the follow-up job that
    keeps latency below the one-minute cron resolution. [queue] defaults to
    ["default"].

    [on_event] and [on_revert] receive the job transaction. All writes must use
    it so the cursor and the application data commit or roll back together. *)

(** {1 Running} *)

val run : t -> Camavel_db.Pool.t -> (unit, string) result
(** [run indexer pool] performs one bounded indexing step. The job handler calls
    this function; tests and administrative tools may call it directly. It does
    network reads before opening the database transaction. *)

val job : t -> string Camavel_db.Jobs.spec
(** [job indexer] is the durable job spec. Its payload is the indexer name. *)

val task : t -> Camavel.Schedule.Task.t
(** [task indexer] is the every-minute cron task that enqueues {!job} with
    [Without_overlapping]. The job enqueues its successor with [available_at]
    when it has not caught up, so indexing latency does not depend on the cron
    resolution. *)

val migrations_dir : string
(** [migrations_dir] is the overlay's [migrations] directory, relative to the
    repository root. Copy the two SQL files into the application's migration
    directory. *)
