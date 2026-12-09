(** The ERC-20 Transfer event used by the indexer tests. *)

type t = { from : Wei.Address.t; to_ : Wei.Address.t; value : Wei.U256.t }

val topic : Wei.Hash.t
val filter : unit -> Wei.Log.filter
val decode : Wei.Log.t -> (t, Wei.Event.error) result
