(** Logs and log filters.

    A log carries the fields that a consumer needs to attribute an event to a
    block and a transaction. A filter follows the JSON-RPC [eth_getLogs] shape:
    the address list is an OR, each topic position is an OR set, and a missing
    or [null] topic position matches anything. *)

type t = {
  address : Address.t;  (** The contract that emitted the log. *)
  topics : Hash.t list;  (** The indexed topics, including topic zero. *)
  data : string;  (** The non-indexed ABI payload. *)
  block_number : Z.t;
  block_hash : Hash.t;
  transaction_hash : Hash.t;
  transaction_index : Z.t;
  log_index : Z.t;
  removed : bool;
      (** [true] when the node marks the log as orphaned by a reorganization. *)
}
(** One log entry. *)

type topic =
  | Any  (** A [null] position: any value matches. *)
  | One of Hash.t  (** One exact value. *)
  | Any_of of Hash.t list  (** An OR set. An empty set matches nothing. *)

type filter = {
  from_block : Block.tag option;
  to_block : Block.tag option;
  address : Address.t list;  (** An empty list does not filter by address. *)
  topics : topic list;  (** An empty list does not filter by topic. *)
  block_hash : Hash.t option;
      (** When set, [from_block] and [to_block] must be absent. *)
}
(** A log filter. *)

type change =
  | Added of t  (** The log is on the canonical chain. *)
  | Removed of t  (** A reorganization orphaned the log. *)

val filter :
  ?from_block:Block.tag ->
  ?to_block:Block.tag ->
  ?address:Address.t list ->
  ?topics:topic list ->
  ?block_hash:Hash.t ->
  unit ->
  filter
(** [filter ?from_block ?to_block ?address ?topics ?block_hash ()] builds a
    filter with empty lists for the unspecified fields. *)

val topic_of_hash : Hash.t -> topic
(** [topic_of_hash hash] is [One hash]. *)

val decode_topic : Yojson.Safe.t -> (topic, string) result
(** [decode_topic json] parses a [null], a hash string, or an array of hash
    strings. *)

val encode_topic : topic -> Yojson.Safe.t
(** [encode_topic topic] is the JSON-RPC shape. *)

val filter_to_json : filter -> Yojson.Safe.t
(** [filter_to_json filter] is the [eth_getLogs] filter object. It omits empty
    lists and absent tags. *)

val of_json : Yojson.Safe.t -> (t, string) result
(** [of_json json] decodes a log entry. *)

val to_json : t -> Yojson.Safe.t
(** [to_json log] is the JSON-RPC log shape. *)

val equal : t -> t -> bool
(** Structural equality. *)

val equal_filter : filter -> filter -> bool
(** Structural equality of filters. *)

val equal_change : change -> change -> bool
(** Structural equality of changes. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter log] prints a one-line diagnostic summary. *)

val pp_filter : Format.formatter -> filter -> unit
(** [pp_filter formatter filter] prints a one-line diagnostic summary. *)

val pp_change : Format.formatter -> change -> unit
(** [pp_change formatter change] prints [Added] or [Removed] and the log. *)
