(** An in-memory application table for the indexer tests. *)

type t
(** An in-memory application table. *)

val create : unit -> t
(** [create ()] is an empty table. *)

val on_event : t -> Camavel_db.Tx.t -> Wei.Log.t -> Transfer.t -> unit
(** Records one row per transaction hash and log index, and increments the
    application count for that key. The cursor is the only exactly-once
    guarantee; this counter exposes a duplicate application. *)

val on_revert : t -> Camavel_db.Tx.t -> Wei_camavel.Indexer.reverted -> unit
(** Removes rows for the reverted block and records the block number. *)

val applied : t -> (string * int) list
(** The application count for each event key. *)

val applied_count : t -> int
(** The number of distinct event keys. *)

val total_applications : t -> int
(** The sum of application counts. *)

val reverted_blocks : t -> int64 list
(** Reverted block numbers in call order. *)

val clear_reverts : t -> unit
