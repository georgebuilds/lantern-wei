(** Internal helpers for the [wei] library. This module is private and is not
    part of the public API. *)

val ok : ('a, 'e) result -> 'a
(** [ok result] is [value] for [Ok value]. Every call site must prove that the
    [Error] branch is unreachable, usually because a preceding check already
    bounded the value, a string has the required length, or a constant is known
    to be in range. A broken invariant raises [Invalid_argument] instead of
    silently producing a wrong value. *)
