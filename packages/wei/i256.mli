(** Signed 256-bit integers in two's-complement form.

    Arithmetic is checked and raises {!Overflow} when the result leaves
    [[-2^255, 2^255 - 1]]. Operations with the [_wrapping] suffix wrap modulo
    [2^256] and then interpret the result as signed. Division by zero raises
    [Division_by_zero].

    The fallible boundary constructors ([of_z], [of_string], [of_be_bytes])
    return results, while arithmetic raises. The split is deliberate: callers
    that build a value from untrusted input handle one result at the boundary,
    and transaction and message builders can use checked arithmetic without
    threading a result through every expression. A result-returning division
    variant is a possible future addition, but it is not part of this API. *)

type t = private Z.t
(** A signed integer in the range [-2^255, 2^255 - 1]. *)

exception Overflow
(** Raised when a checked operation leaves the signed range. *)

val zero : t
(** Zero. *)

val one : t
(** One. *)

val min_value : t
(** [-2^255]. *)

val max_value : t
(** [2^255 - 1]. *)

val of_z : Z.t -> (t, [ `Out_of_range ]) result
(** [of_z number] checks that [number] is in range. *)

val of_int : int -> (t, [ `Out_of_range ]) result
(** [of_int number] checks that [number] is in range. *)

val of_string : string -> (t, [ `Invalid | `Out_of_range ]) result
(** [of_string text] parses a signed decimal integer or a [0x]- or [0X]-prefixed
    256-bit word. A decimal value is limited to 78 digits after an optional
    leading [-]; longer decimal input returns [`Out_of_range] without building a
    number. Leading zeroes are accepted within that cap. A hexadecimal word is
    interpreted as unsigned first, so [0xff] is [255] and a full 32-byte
    [0xffff...ff] is [-1]. Hexadecimal input longer than 66 characters is
    rejected as [`Invalid] without building a number. *)

val to_z : t -> Z.t
(** [to_z number] is the arbitrary-precision signed view. *)

val to_string : t -> string
(** [to_string number] is the decimal representation. *)

val to_be_bytes : t -> string
(** [to_be_bytes number] is the 32-byte two's-complement representation. *)

val of_be_bytes : string -> (t, [ `Invalid | `Out_of_range ]) result
(** [of_be_bytes bytes] interprets exactly 32 bytes as two's complement. *)

val to_int : t -> int option
(** [to_int number] is [Some integer] when [number] fits in an [int]. *)

val add : t -> t -> t
(** [add left right] raises {!Overflow} when the sum is out of range. *)

val sub : t -> t -> t
(** [sub left right] raises {!Overflow} when the difference is out of range. *)

val mul : t -> t -> t
(** [mul left right] raises {!Overflow} when the product is out of range. *)

val neg : t -> t
(** [neg number] raises {!Overflow} for [min_value]. *)

val div : t -> t -> t
(** [div left right] truncates toward zero. Raises [Division_by_zero] when
    [right] is zero. *)

val rem : t -> t -> t
(** [rem left right] has the sign of [left]. Raises [Division_by_zero] when
    [right] is zero. *)

val add_wrapping : t -> t -> t
(** [add_wrapping left right] adds modulo [2^256]. *)

val sub_wrapping : t -> t -> t
(** [sub_wrapping left right] subtracts modulo [2^256]. *)

val mul_wrapping : t -> t -> t
(** [mul_wrapping left right] multiplies modulo [2^256]. *)

val equal : t -> t -> bool
(** [equal left right] is [true] when the integers are equal. *)

val compare : t -> t -> int
(** [compare left right] is the usual integer ordering. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter number] prints the decimal representation. *)
