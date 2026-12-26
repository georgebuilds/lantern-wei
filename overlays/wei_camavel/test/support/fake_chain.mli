(** A fake canonical chain with retained orphaned blocks, for indexer tests. *)

type block
(** A block retained by the fake chain. *)

type t
(** A fake canonical chain. *)

val create : unit -> t
(** [create ()] is an empty chain. *)

val set_chain :
  t ->
  finalized:int64 ->
  (int64 * int * (Wei.Address.t * Wei.Address.t * Wei.U256.t) list) list ->
  unit
(** [set_chain chain ~finalized entries] replaces the canonical chain with
    [(number, hash_seed, transfers)]. Old canonical blocks remain available by
    hash, as an archive node keeps them. *)

val transport :
  ?block_available:(int64 -> bool) ->
  ?on_get_logs:(unit -> unit) ->
  t ->
  Wei_eio.Transport.t
(** A JSON-RPC transport for the chain. It supports [eth_chainId],
    [eth_blockNumber], [eth_getBlockByNumber] (including [latest] and
    [finalized]), [eth_getBlockByHash], and [eth_getLogs]. *)

val address : int -> Wei.Address.t
(** A deterministic test address. *)

val number : block -> int64
(** [number block] is the block number. *)

val hash : block -> Wei.Hash.t
(** [hash block] is the block hash. *)
