(** Thirty-two byte values, used for hashes and other fixed-size words. *)

type t
(** A hash is a 32-byte string. The constructor is hidden so that a hash always
    has the right length. *)

(** The reason a value was rejected. *)
type error =
  | Hex of Hex.error  (** The hexadecimal encoding was malformed. *)
  | Wrong_length of int  (** The value has the wrong number of bytes. *)

val of_bytes : string -> (t, error) result
(** [of_bytes bytes] wraps exactly 32 bytes. *)

val of_hex : string -> (t, error) result
(** [of_hex text] parses a [0x]-prefixed, 64-digit hexadecimal value. *)

val to_bytes : t -> string
(** [to_bytes hash] is the 32-byte representation. *)

val to_hex : t -> string
(** [to_hex hash] is the lowercase [0x]-prefixed representation. *)

val zero : t
(** The all-zero hash. *)

val equal : t -> t -> bool
(** [equal left right] is [true] when the two hashes have the same bytes. *)

val compare : t -> t -> int
(** [compare left right] orders hashes lexicographically by their bytes. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter hash] prints the lowercase hexadecimal representation. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

module Map : Map.S with type key = t
(** A map keyed by hashes. *)
