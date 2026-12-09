(** Reorganization detection for an indexed chain position. *)

open Wei

type reverted = { block_number : int64; block_hash : Hash.t }
(** One orphaned block, newest first. *)

val find_common :
  Provider.t ->
  start_block:int64 ->
  cursor:int64 * Hash.t ->
  (reverted list * (int64 * Hash.t) option, Error.t) result
(** [find_common provider ~start_block ~cursor] checks whether the canonical
    block at the cursor height still has the cursor hash. If it does, the result
    is [([], Some cursor)].

    If it does not, the function follows the orphaned chain through
    [eth_getBlockByHash] parent links and compares each height with
    [eth_getBlockByNumber]. It returns the orphaned blocks newest first and the
    last common block, or [None] when the fork reaches below [start_block].

    A missing orphan header, a pruned canonical block, or a transport failure is
    [Error]; the caller should retry rather than guess a rewind point. *)
