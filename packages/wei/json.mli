(** Small, strict JSON helpers used by the RPC codecs.

    Ethereum JSON-RPC encodes quantities and data as hexadecimal strings, so the
    helpers here return human-readable errors with the field path. They are
    private to the library. *)

val member : string -> Yojson.Safe.t -> Yojson.Safe.t option
(** [member name json] is the field [name] when [json] is an object. *)

val required :
  string -> string -> Yojson.Safe.t -> (Yojson.Safe.t, string) result
(** [required path name json] is the field [name]. [path] prefixes the error
    message. *)

val field :
  string ->
  string ->
  (string -> Yojson.Safe.t -> ('a, string) result) ->
  Yojson.Safe.t ->
  ('a, string) result
(** [field path name decode json] requires the field [name] and applies [decode]
    with the field path. *)

val field_list :
  string ->
  string ->
  (Yojson.Safe.t -> ('a, string) result) ->
  Yojson.Safe.t ->
  ('a list, string) result
(** [field_list path name element json] requires the array field [name]. *)

val string : string -> Yojson.Safe.t -> (string, string) result
(** [string path json] requires a JSON string. *)

val bool : string -> Yojson.Safe.t -> (bool, string) result
(** [bool path json] requires a JSON boolean. *)

val float : string -> Yojson.Safe.t -> (float, string) result
(** [float path json] accepts a JSON number, including an integer. *)

val quantity : string -> Yojson.Safe.t -> (Z.t, string) result
(** [quantity path json] parses a hexadecimal quantity. *)

val u256 : string -> Yojson.Safe.t -> (U256.t, string) result
(** [u256 path json] parses a hexadecimal quantity and requires it to fit 256
    bits. *)

val hash : string -> Yojson.Safe.t -> (Hash.t, string) result
(** [hash path json] parses a 32-byte hexadecimal data value. *)

val address : string -> Yojson.Safe.t -> (Address.t, string) result
(** [address path json] parses a 20-byte address. *)

val data : string -> Yojson.Safe.t -> (string, string) result
(** [data path json] parses a hexadecimal data value, preserving leading zero
    bytes. *)

val list :
  string ->
  (Yojson.Safe.t -> ('a, string) result) ->
  Yojson.Safe.t ->
  ('a list, string) result
(** [list path element json] decodes a JSON array. *)

val option :
  (Yojson.Safe.t -> ('a, string) result) ->
  Yojson.Safe.t ->
  ('a option, string) result
(** [option decode json] maps JSON [null] to [None]. *)
