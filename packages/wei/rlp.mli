(** Canonical Recursive Length Prefix (RLP) encoding.

    RLP encodes byte strings and nested lists of byte strings. The decoder is
    bounded and rejects every non-canonical encoding: a single byte below [0x80]
    must be encoded as itself, short and long forms must not overlap, and
    lengths must not have leading zeroes.

    The limits are checked before any payload is copied, so an untrusted length
    cannot force a large allocation. *)

(** An RLP value. *)
type t =
  | String of string  (** A byte string. *)
  | List of t list  (** A list of values. *)

(** The reason a string was rejected. *)
type error =
  | Truncated  (** The input ends in the middle of a value. *)
  | Non_canonical of int
      (** The encoding at this byte offset is not canonical. *)
  | Trailing_bytes of int  (** This many bytes follow the first value. *)
  | Too_deep  (** The nesting exceeds [limits.max_depth]. *)
  | Too_large  (** A payload exceeds [limits.max_size]. *)
  | Too_many_items  (** The value has more than [limits.max_items] items. *)

type limits = {
  max_depth : int;  (** Maximum list nesting. The default is 32. *)
  max_size : int;  (** Maximum payload size in bytes. The default is 16 MiB. *)
  max_items : int;
      (** Maximum number of decoded values, including the top-level value. The
          default is 65536. This bounds the list overhead that [max_size] alone
          does not cover. A default-sized limit keeps a maximum-size EIP-2930
          access list decodable while still rejecting an attacker-controlled
          item count early. *)
}
(** Decoder limits. *)

val default_limits : limits
(** The default limits. *)

val encode : t -> string
(** [encode value] is the canonical encoding of [value]. *)

val decode : ?limits:limits -> string -> (t, error) result
(** [decode ?limits input] parses exactly one canonical value. It rejects
    trailing bytes rather than returning a prefix.

    Raises [Invalid_argument] when a limit is negative. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter value] prints a compact diagnostic representation. Byte
    strings are shown as hexadecimal. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val equal : t -> t -> bool
(** [equal left right] is structural equality. *)
