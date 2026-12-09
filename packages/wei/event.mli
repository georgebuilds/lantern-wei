(** Runtime support for generated event bindings.

    A generated event module checks topic zero, checks the indexed topic count,
    decodes indexed value types from their 32-byte topics, decodes the
    non-indexed payload, and assembles the event record. Indexed reference types
    such as [string], [bytes], arrays, and structs only have a topic hash, so
    they decode to {!Hash.t} rather than to their original value. *)

(** The reason an event log was rejected. *)
type error =
  | Wrong_topic_count of { expected : int; actual : int }
      (** The log has the wrong number of topics. *)
  | Wrong_topic of { index : int; expected : Hash.t; actual : Hash.t }
      (** An indexed topic does not match the expected hash. *)
  | Missing_topic of int  (** The indexed topic position is absent. *)
  | Decode_topic of { index : int; error : Abi.error }
      (** An indexed topic does not decode as its declared value type. *)
  | Decode_data of Abi.error  (** The non-indexed payload does not decode. *)
  | Unexpected_data of int
      (** An event with no non-indexed parameters carries payload bytes anyway.
      *)
  | Not_a_value_type
      (** An indexed value decoder was called with a reference type. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val indexed_topics :
  ?topic:Hash.t -> indexed:int -> Log.t -> (Hash.t list, error) result
(** [indexed_topics ?topic ~indexed log] checks the topic count and, when
    [topic] is given, topic zero. It returns the indexed topics in order.

    [indexed] is the number of indexed event parameters. A non-anonymous event
    has one extra topic for the signature hash. An anonymous event has none. *)

val all_topics : indexed:int -> Log.t -> (Hash.t list, error) result
(** [all_topics ~indexed log] checks the topic count for an anonymous event and
    returns every topic. *)

val indexed_value : 'a Abi.ty -> index:int -> Hash.t list -> ('a, error) result
(** [indexed_value ty ~index topics] decodes the value-type indexed parameter at
    [index]. Reference types must use {!indexed_hash}. *)

val indexed_hash : index:int -> Hash.t list -> (Hash.t, error) result
(** [indexed_hash ~index topics] returns the topic hash at [index]. *)

val decode_data : 'a Abi.ty -> string -> ('a, error) result
(** [decode_data ty data] decodes the non-indexed payload. *)

val decode_data_tuple : 'a Abi.ty -> string -> ('a, error) result
(** [decode_data_tuple ty data] decodes a multi-parameter non-indexed payload
    without the outer offset of a single dynamic value. *)

val check_empty_data : string -> (unit, error) result
(** [check_empty_data data] is [Ok ()] only when [data] is empty. *)

val filter_topics : ?topic:Hash.t -> Hash.t list option list -> Log.topic list
(** [filter_topics ?topic positions] builds the topic positions for
    [Wei.Log.filter]. A [None] position is [Wei.Log.Any], and [Some hashes] is
    [Wei.Log.Any_of hashes], so an empty list matches nothing.

    Trailing [None] positions are omitted, because a missing topic position
    already matches anything. *)

val indexed_filter : 'a Abi.ty -> 'a -> Hash.t
(** [indexed_filter ty value] is the topic hash for an indexed value-type
    filter. It raises [Invalid_argument] when [value] does not fit [ty] or when
    [ty] is a reference type. *)
