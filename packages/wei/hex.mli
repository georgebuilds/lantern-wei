(** Canonical hexadecimal encodings for Ethereum data and quantities.

    Ethereum JSON-RPC uses two hexadecimal encodings that are easy to confuse.
    Data, such as addresses, hashes, and bytecode, keeps leading zero bytes
    ([0x00ab]). Quantities, such as block numbers and balances, must not have
    leading zeroes ([0xab]).

    Both encodings produced here are lowercase and include the [0x] prefix.
    Decoders accept uppercase digits, but they require the lowercase [0x]
    prefix. *)

(** The reason a string was rejected. *)
type error =
  | Missing_prefix  (** The string does not start with [0x]. *)
  | Odd_length  (** The hexadecimal payload has an odd number of digits. *)
  | Invalid_char of int
      (** The character at this byte offset in the input is not hexadecimal. *)
  | Leading_zero  (** A quantity has a leading zero, as in [0x00ab]. *)
  | Empty_quantity  (** A quantity is just [0x] with no digits. *)

val encode : string -> string
(** [encode bytes] is the data encoding of [bytes], with the [0x] prefix. *)

val decode : string -> (string, error) result
(** [decode text] parses a data encoding. Leading zero bytes are preserved. *)

val encode_quantity : Z.t -> string
(** [encode_quantity number] is the minimal quantity encoding of a non-negative
    integer. Zero is [0x0]. Raises [Invalid_argument] if [number] is negative.
*)

val decode_quantity : string -> (Z.t, error) result
(** [decode_quantity text] parses a quantity encoding. It rejects an empty
    payload and payloads with leading zeroes. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)
