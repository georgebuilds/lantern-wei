(** A per-address nonce manager.

    The manager keeps one mutex and one next-nonce value for each address. It
    reads the pending nonce from the node the first time an address is used,
    increments the value locally after a successful send, and resynchronizes
    after a nonce error.

    {b One process only.} The manager is safe for concurrent fibers and domains
    inside one process. Several processes that share one key need external
    coordination; this manager cannot see their sends. Use one process per key,
    or coordinate through a queue or a KMS that owns the nonce. *)

open Wei

type t
(** A nonce manager. *)

val create : unit -> t
(** [create ()] is an empty nonce manager. *)

val with_nonce :
  t ->
  Provider_core.t ->
  Address.t ->
  (nonce:U256.t -> ('a, Error.t) result) ->
  ('a, Error.t) result
(** [with_nonce manager provider address fn] holds the address mutex, chooses
    the next nonce, and calls [fn ~nonce]. A successful call advances the local
    nonce. A nonce error resynchronizes from the pending nonce and retries [fn]
    once. The callback must be idempotent with respect to the nonce it receives;
    it is called again with a new nonce after a resync. *)

val resync : t -> Provider_core.t -> Address.t -> (U256.t, Error.t) result
(** [resync manager provider address] reads the pending nonce and makes it the
    next nonce. *)

val peek : t -> Address.t -> U256.t option
(** [peek manager address] is the locally known next nonce, if any. It must be
    called from an Eio context because it takes the address mutex. *)
