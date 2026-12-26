(** Typed Ethereum ABI witnesses and codec.

    A witness is both the type of an OCaml value and the description of its
    Solidity type. One value drives encoding, decoding, the canonical type
    string, and the function selector, so the four cannot disagree.

    Decoding is strict. Dynamic offsets must be canonical, padding bytes must be
    zero, integers must fit their declared width, and every byte of the input
    must belong to the decoded value. Every failure is returned as [Error],
    including an invalid witness such as [Uint 7] or [Fixed_bytes 0]. Only
    negative limits and internal misuse, such as [static_size] on a dynamic
    type, raise [Invalid_argument]. *)

(** A typed ABI value witness. The index is the OCaml representation.

    A witness is trusted as a type description, so the public constructors can
    build an invalid one, but encoding and decoding validate it: {!encode} and
    {!decode} return {!Invalid_bits} or {!Invalid_fixed_bytes} instead of
    raising. Build witnesses with the values in this module and with {!record},
    {!tuple}, or the tuple helpers.

    [Uint bits] and [Int bits] accept widths from 8 to 256 in steps of 8 and
    produce {!U256.t} and {!I256.t}. [Uint_small bits] and [Int_small bits]
    accept widths up to 48 and produce [int], matching the threshold that viem
    uses so that both sides of an application agree.

    [Record] describes a Solidity struct or tuple. {!record} and {!tuple} build
    one from named fields, a getter for each field, and a curried constructor.
    The getters and the constructor must describe the same fields in the same
    order; the raw [Record] constructor does not check that agreement. Arrays
    and tuples nest to the depth allowed by the decoder limits. *)
type _ ty =
  | Address : Address.t ty  (** A 20-byte address. *)
  | Bool : bool ty  (** A Solidity [bool]. *)
  | Uint : int -> U256.t ty
      (** An unsigned integer of the given bit width, as [U256.t]. *)
  | Int : int -> I256.t ty
      (** A signed integer of the given bit width, as [I256.t]. *)
  | Uint_small : int -> int ty
      (** An unsigned integer of at most 48 bits, as [int]. *)
  | Int_small : int -> int ty
      (** A signed integer of at most 48 bits, as [int]. *)
  | Fixed_bytes : int -> string ty  (** [bytesN], with [N] from 1 to 32. *)
  | String : string ty  (** A Solidity [string]. *)
  | Bytes : string ty  (** Dynamic [bytes]. *)
  | Array : 'a ty -> 'a list ty  (** A dynamic array [T[]]. *)
  | Fixed_array : int * 'a ty -> 'a list ty  (** A fixed array [T[k]]. *)
  | Record : {
      record_name : string;
      record_tuple : bool;
      record_fields : ('r, 'k) fields;
      record_make : 'k;
    }
      -> 'r ty
      (** A struct or tuple. [record_fields] and [record_make] must describe the
          same fields in the same order. Build it with {!record}, {!tuple}, or
          the tuple helpers rather than by hand. *)

and ('r, 'a) field = {
  field_name : string;
  field_ty : 'a ty;
  field_get : 'r -> 'a;
}

and ('r, 'k) fields =
  | Nil : ('r, 'r) fields
  | Cons : ('r, 'a) field * ('r, 'k) fields -> ('r, 'a -> 'k) fields

val uint256 : U256.t ty
(** [uint256] is [Uint 256]. *)

val int256 : I256.t ty
(** [int256] is [Int 256]. *)

val address : Address.t ty
(** [address] is [Address]. *)

val bool : bool ty
(** [bool] is [Bool]. *)

val bytes : string ty
(** [bytes] is [Bytes], a dynamic byte string. *)

val string : string ty
(** [string] is [String], a UTF-8 string in Solidity and an OCaml [string]. *)

val field : string -> 'a ty -> ('r -> 'a) -> ('r, 'a) field
(** [field name ty get] describes one struct field. [get] projects the OCaml
    record. *)

val record : string -> ('r, 'k) fields -> 'k -> 'r ty
(** [record name fields make] describes a Solidity struct.

    [fields] lists the fields in declaration order and [make] is the curried
    constructor, with one argument per field. For example:

    {[
    type transfer = { from : Address.t; to_ : Address.t; value : U256.t }

    let transfer =
      Abi.record "Transfer"
        Abi.
          [
            field "from" address (fun value -> value.from);
            field "to" address (fun value -> value.to_);
            field "value" uint256 (fun value -> value.value);
          ]
        (fun from to_ value -> { from; to_; value })
    ]} *)

val tuple : string -> ('r, 'k) fields -> 'k -> 'r ty
(** [tuple name fields make] is {!record} for a tuple. Its canonical type is the
    parenthesized field list, and [name] is only used by EIP-712. *)

val tuple2 : 'a ty -> 'b ty -> ('a * 'b) ty
(** A two-element tuple. *)

val tuple3 : 'a ty -> 'b ty -> 'c ty -> ('a * 'b * 'c) ty
(** A three-element tuple. *)

val tuple4 : 'a ty -> 'b ty -> 'c ty -> 'd ty -> ('a * 'b * 'c * 'd) ty
(** A four-element tuple. *)

val pp_ty : Format.formatter -> 'a ty -> unit
(** [pp_ty formatter ty] prints the canonical ABI type. *)

val type_string : 'a ty -> string
(** [type_string ty] is the canonical ABI type, such as [uint256],
    [(address,uint256)], or [uint8[3][]]. *)

val record_name : 'a ty -> string option
(** [record_name ty] is the struct name for a non-tuple record. *)

val is_tuple : 'a ty -> bool
(** [is_tuple ty] is [true] for a tuple descriptor. *)

val is_dynamic : 'a ty -> bool
(** [is_dynamic ty] is [true] when the encoding has a head offset and a tail.
    Strings, bytes, dynamic arrays, and aggregates containing a dynamic field
    are dynamic. *)

(** The parameter list of a function. The first index is the curried OCaml
    function type that the arguments produce, and the second is the result.

    Warning: the two constructors below reuse the empty-list and cons names, so
    inside a scope with [open Abi] an ordinary list literal is parsed as a
    [params] value and shadows [list]. Use the sugar deliberately, and qualify
    ordinary list expressions that share the scope. The sugar is kept in this
    release; distinct [Nil] and [Cons] constructors would be a breaking change
    and are reserved for a later milestone. *)
type ('k, 'r) params =
  | [] : ('r, 'r) params  (** No arguments. *)
  | ( :: ) : 'a ty * ('k, 'r) params -> ('a -> 'k, 'r) params
      (** One argument followed by the rest. *)

val signature : string -> ('k, 'r) params -> string
(** [signature name params] is the canonical signature, such as
    [transfer(address,uint256)]. *)

val selector : string -> ('k, 'r) params -> string
(** [selector name params] is the four-byte function or error selector. *)

val selector_hex : string -> ('k, 'r) params -> string
(** [selector_hex name params] is {!selector} as [0x]-prefixed hex. *)

(** The reason a value was rejected. *)
type error =
  | Invalid_bits of int
      (** An integer width is not a multiple of 8 in range. *)
  | Invalid_fixed_bytes of int  (** A fixed-bytes width is outside 1 to 32. *)
  | Invalid_bool  (** A bool word is not exactly 0 or 1. *)
  | Integer_out_of_range of { bits : int; value : string }
      (** The value does not fit the declared width. *)
  | Wrong_fixed_bytes_length of { expected : int; actual : int }
  | Wrong_array_length of { expected : int; actual : int }
  | Unexpected_end of int  (** The encoding ends in the middle of a value. *)
  | Invalid_offset of int  (** An offset is out of range or not word-aligned. *)
  | Non_canonical_offset of int
      (** A dynamic offset does not point to the next tail. *)
  | Non_canonical_padding of int  (** A padding byte is not zero. *)
  | Too_deep  (** An aggregate exceeds [limits.max_depth]. *)
  | Too_many_items  (** An array exceeds [limits.max_array_length]. *)
  | Too_large  (** The input exceeds [limits.max_input_bytes]. *)
  | Trailing_bytes of int  (** Bytes follow the decoded value. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val encode : 'a ty -> 'a -> (string, error) result
(** [encode ty value] is the ABI encoding of one value, including the head
    offset and tail for a dynamic value. A fixed array of the wrong length, a
    fixed-bytes value of the wrong length, or an integer outside its declared
    width is rejected. An invalid witness, such as [Uint 7], returns
    [Error (Invalid_bits 7)]; it does not raise. *)

val encode_args : ('k, (string, error) result) params -> 'k
(** [encode_args params] is a curried encoder. Apply it to the arguments to
    obtain their ABI encoding:

    {[
    let data = Abi.encode_args Abi.[ uint256; address ] amount recipient
    ]}

    The result is [Error] when a runtime value does not fit its witness. The
    argument offsets are relative to the start of the argument block, which is
    what a function call needs after its selector. *)

val encode_call : selector:string -> ('k, (string, error) result) params -> 'k
(** [encode_call ~selector params] is {!encode_args} with the four-byte selector
    prepended, producing complete calldata. *)

type limits = {
  max_input_bytes : int;  (** Maximum input size. The default is 16 MiB. *)
  max_array_length : int;
      (** Maximum number of elements in one dynamic or fixed array. The default
          is 1,000,000. *)
  max_depth : int;  (** Maximum aggregate nesting. The default is 32. *)
}
(** Decoder limits. *)

val default_limits : limits
(** The default decoder limits. *)

val decode : ?limits:limits -> 'a ty -> string -> ('a, error) result
(** [decode ?limits ty input] decodes exactly one ABI value. It rejects trailing
    bytes, non-canonical offsets, non-zero padding, and out-of-range integers.
    Raises [Invalid_argument] when a limit is negative. *)

val decode_tuple : ?limits:limits -> 'a ty -> string -> ('a, error) result
(** [decode_tuple ?limits ty input] decodes the contents of a tuple or struct
    witness without the outer offset that a single dynamic value carries.

    Function outputs, event data, and custom error payloads are encoded as the
    tuple of their values. Use this function for a multi-value tuple; for one
    value, {!decode} is the right entry point. Raises [Invalid_argument] when
    [ty] is not a record witness or a limit is negative. *)

(** One event parameter, with its Solidity name and indexed flag. *)
type event_param =
  | Event_param : { name : string; indexed : bool; ty : 'a ty } -> event_param

val event_param : string -> indexed:bool -> 'a ty -> event_param
(** [event_param name ~indexed ty] describes one event parameter. *)

val equal_event_param : event_param -> event_param -> bool
(** [equal_event_param left right] compares the name, indexed flag, and
    canonical type. *)

val pp_event_param : Format.formatter -> event_param -> unit
(** [pp_event_param formatter param] prints the Solidity name, indexed marker,
    and canonical type. *)

val event_signature : string -> event_param list -> string
(** [event_signature name params] is the canonical event signature. *)

val event_topic : string -> event_param list -> Hash.t
(** [event_topic name params] is topic zero, the Keccak-256 hash of the
    signature. *)

val is_value_type : 'a ty -> bool
(** [is_value_type ty] is [true] for types that an indexed event parameter
    stores directly. Arrays, structs, strings, and bytes are hashed instead. *)

val indexed_topic : 'a ty -> 'a -> (Hash.t, error) result
(** [indexed_topic ty value] is the topic for an indexed event parameter per the
    Solidity ABI specification: the 32-byte word for a value type,
    [keccak256(value)] for [string] and [bytes], and the Keccak-256 hash of the
    in-place concatenated element or member encoding (with nested values and
    bytes padded to 32-byte multiples and no length prefixes or offsets) for
    arrays and structs. *)

(** Decoded revert data. *)
type revert =
  | Reason of string  (** [Error(string)]. *)
  | Panic of U256.t  (** [Panic(uint256)]. *)
  | Custom of { selector : string; data : string }
      (** A custom error or malformed standard error. *)
  | Empty  (** No revert data. *)

val error_selector : string
(** The four-byte selector of [Error(string)], [0x08c379a0]. *)

val panic_selector : string
(** The four-byte selector of [Panic(uint256)], [0x4e487b71]. *)

val encode_reason : string -> string
(** [encode_reason message] is the revert data of [Error(string)]. *)

val encode_panic : U256.t -> string
(** [encode_panic code] is the revert data of [Panic(uint256)]. *)

val equal_revert : revert -> revert -> bool
(** [equal_revert left right] is structural equality. *)

val pp_revert : Format.formatter -> revert -> unit
(** [pp_revert formatter revert] prints a diagnostic form. *)

val decode_revert : string -> revert
(** [decode_revert data] classifies revert data. A standard error whose payload
    does not decode is returned as [Custom] rather than discarded. *)
