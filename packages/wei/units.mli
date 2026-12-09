(** Decimal parsing and formatting for ether, gwei, and token amounts.

    Parsing does not use floating point. Every value is accumulated in a
    {!U256.t}, so the result is exact and checked. *)

(** The reason a decimal string was rejected. *)
type error =
  | Empty  (** The string is empty. *)
  | Invalid_character of int
      (** The character at this offset is not allowed. *)
  | Multiple_points  (** The string contains more than one decimal point. *)
  | Missing_digits  (** The integer or fractional part has no digits. *)
  | Negative  (** A negative amount was supplied to an unsigned parser. *)
  | Too_many_decimals  (** The fraction has more digits than the scale. *)
  | Overflow  (** The amount does not fit in a {!U256.t}. *)

val parse : ?decimals:int -> string -> (U256.t, error) result
(** [parse ?decimals text] parses a non-negative decimal amount.

    [decimals] is the number of fractional digits in the unit, and defaults to
    18 (ether). Both [1] and [1.5] are accepted, as are [.5] and [1.]. Extra
    fractional digits are allowed only when they are zero. *)

val format : ?decimals:int -> U256.t -> string
(** [format ?decimals number] prints a decimal amount. Trailing fractional
    zeroes are removed. [decimals] defaults to 18. *)

val parse_ether : string -> (U256.t, error) result
(** [parse_ether text] is [parse ~decimals:18 text]. *)

val format_ether : U256.t -> string
(** [format_ether number] is [format ~decimals:18 number]. *)

val parse_gwei : string -> (U256.t, error) result
(** [parse_gwei text] is [parse ~decimals:9 text]. *)

val format_gwei : U256.t -> string
(** [format_gwei number] is [format ~decimals:9 number]. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)
