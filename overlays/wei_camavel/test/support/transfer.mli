(** The ERC-20 Transfer event used by the indexer tests. *)

type t = { from : Wei.Address.t; to_ : Wei.Address.t; value : Wei.U256.t }

val topic : Wei.Hash.t
(** The ERC-20 [Transfer] topic zero. *)

val filter : unit -> Wei.Log.filter
(** [filter ()] is a filter with the [Transfer] topic. *)

val decode : Wei.Log.t -> (t, Wei.Event.error) result
(** [decode log] decodes a [Transfer] log. *)
