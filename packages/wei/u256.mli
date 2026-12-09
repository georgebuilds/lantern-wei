(** Unsigned 256-bit integers.

    The representation is a private [Z.t], so reads are free and construction is
    checked. Arithmetic follows Ethereum conventions: ordinary operations are
    checked and raise {!Overflow}, while operations with the [_wrapping] suffix
    wrap modulo [2^256]. Division by zero raises [Division_by_zero].

    The fallible boundary constructors ([of_z], [of_string], [of_be_bytes])
    return results, while arithmetic raises. The split is deliberate: callers
    that build a value from untrusted input handle one result at the boundary,
    and transaction and message builders can use checked arithmetic without
    threading a result through every expression. A result-returning division
    variant is a possible future addition, but it is not part of this API. *)

type t = private Z.t
(** An unsigned integer in the range [0, 2^256 - 1]. *)

exception Overflow
(** Raised when a checked operation leaves the [0, 2^256 - 1] range. *)

val zero : t
(** Zero. *)

val one : t
(** One. *)

val max_value : t
(** [2^256 - 1]. *)

val of_z : Z.t -> (t, [ `Out_of_range ]) result
(** [of_z number] checks that [number] is in range. *)

val of_int : int -> (t, [ `Out_of_range ]) result
(** [of_int number] checks that [number] is non-negative and in range. *)

val of_string : string -> (t, [ `Invalid | `Out_of_range ]) result
(** [of_string text] parses a decimal integer or a [0x]- or [0X]-prefixed
    256-bit hexadecimal value. A decimal value is limited to 78 digits, the
    width of [2^256 - 1]; longer decimal input returns [`Out_of_range] without
    building a number. Leading zeroes are accepted within that cap. Hexadecimal
    leading zeroes are accepted, and hexadecimal input longer than 66 characters
    is rejected as [`Invalid] without building a number. Negative hexadecimal
    and negative decimal input are rejected. *)

val to_z : t -> Z.t
(** [to_z number] is the arbitrary-precision view. *)

val to_string : t -> string
(** [to_string number] is the decimal representation. *)

val to_hex : t -> string
(** [to_hex number] is the canonical quantity encoding, with a [0x] prefix. *)

val to_be_bytes : t -> string
(** [to_be_bytes number] is a 32-byte big-endian representation. *)

val of_be_bytes : string -> (t, [ `Invalid | `Out_of_range ]) result
(** [of_be_bytes bytes] parses exactly 32 big-endian bytes. *)

val to_int : t -> int option
(** [to_int number] is [Some integer] when [number] fits in an [int]. *)

val add : t -> t -> t
(** [add left right] raises {!Overflow} when the sum is at least [2^256]. *)

val sub : t -> t -> t
(** [sub left right] raises {!Overflow} when [right] is greater than [left]. *)

val mul : t -> t -> t
(** [mul left right] raises {!Overflow} when the product is at least [2^256]. *)

val div : t -> t -> t
(** [div left right] is integer division. Raises [Division_by_zero] when [right]
    is zero. *)

val rem : t -> t -> t
(** [rem left right] is the remainder. Raises [Division_by_zero] when [right] is
    zero. *)

val add_wrapping : t -> t -> t
(** [add_wrapping left right] adds modulo [2^256]. *)

val sub_wrapping : t -> t -> t
(** [sub_wrapping left right] subtracts modulo [2^256]. *)

val mul_wrapping : t -> t -> t
(** [mul_wrapping left right] multiplies modulo [2^256]. *)

val mul_div : t -> t -> t -> rounding:[ `Down | `Up ] -> t
(** [mul_div left right divisor ~rounding] computes [left * right / divisor]
    with full intermediate precision. [rounding] is [`Down] or [`Up]. Raises
    [Division_by_zero] when [divisor] is zero, and {!Overflow} when the result
    does not fit. *)

val equal : t -> t -> bool
(** [equal left right] is [true] when the integers are equal. *)

val compare : t -> t -> int
(** [compare left right] is the usual integer ordering. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter number] prints the decimal representation. *)
