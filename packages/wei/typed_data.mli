(** EIP-712 typed structured data.

    Two APIs share one hashing implementation:

    - The typed API reuses {!Abi.Record} descriptors. The record name is the
      EIP-712 struct name, the field names are the member names, and the field
      witnesses produce the member types. It is the API that generated bindings
      in M4 will use.
    - The dynamic API parses the [eth_signTypedData_v4] JSON envelope, which is
      what a wallet or a browser sends. It validates and hashes the message
      without a generated descriptor.

    Both produce the EIP-712 digest
    [keccak256("\x19\x01" || domainSeparator || hashStruct(message))]. *)

type domain = {
  name : string option;  (** The application name. *)
  version : string option;  (** The application version. *)
  chain_id : U256.t option;  (** The chain id. *)
  verifying_contract : Address.t option;  (** The verifying contract. *)
  salt : Hash.t option;  (** A 32-byte domain salt. *)
}
(** The EIP-712 domain. Every field is optional, and the present fields define
    the canonical [EIP712Domain] type. *)

type 'a t
(** A typed EIP-712 struct descriptor. *)

(** The reason a value was rejected. *)
type error =
  | Invalid_json of string  (** Yojson rejected the document. *)
  | Too_large  (** The input exceeds [limits.max_bytes]. *)
  | Too_deep  (** A value or the JSON nests too deeply. *)
  | Too_many_types  (** More type definitions than the limit. *)
  | Too_many_fields  (** More fields than the limit. *)
  | Too_many_values  (** An array exceeds the length limit. *)
  | Missing_field of { type_ : string; field : string }
      (** A declared struct field is absent from the value. *)
  | Missing_type of string  (** A required type is not declared. *)
  | Unknown_type of string  (** A type name cannot be resolved. *)
  | Invalid_type of string  (** A type name or width is invalid. *)
  | Cyclic_type of string  (** The type graph is recursive. *)
  | Invalid_value of { path : string; reason : string }
      (** A value does not fit its declared type. *)
  | Not_a_struct  (** The descriptor is not a named struct. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val of_abi : 'a Abi.ty -> ('a t, error) result
(** [of_abi ty] wraps a named record descriptor.

    The descriptor must be a non-tuple [Abi.Record] with a valid identifier
    name. Every nested record must also be named, field names must be valid
    identifiers, integer widths must be valid, and fixed arrays must be
    non-empty. EIP-712 has no tuples, so a tuple descriptor is rejected. *)

val domain_separator : domain -> Hash.t
(** [domain_separator domain] is the EIP-712 domain separator. Only the present
    fields appear in the [EIP712Domain] type, in the canonical order [name],
    [version], [chainId], [verifyingContract], [salt]. *)

val hash_struct : 'a t -> 'a -> (Hash.t, error) result
(** [hash_struct descriptor value] is [hashStruct(value)]. It returns an error
    when a field value does not fit its descriptor, such as a fixed array of the
    wrong length. *)

val hash : domain -> 'a t -> 'a -> (Hash.t, error) result
(** [hash domain descriptor value] is the final signing digest. *)

type dynamic
(** A parsed dynamic typed-data message, with the domain and message hashes
    computed at parse time. *)

type limits = {
  max_bytes : int;  (** Maximum input size. The default is 1 MiB. *)
  max_types : int;
      (** Maximum number of type definitions. The default is 256. *)
  max_fields : int;  (** Maximum total fields. The default is 4096. *)
  max_array_length : int;
      (** Maximum runtime or fixed array length. The default is 100,000. *)
  max_depth : int;  (** Maximum array and struct nesting. The default is 32. *)
}
(** Parser limits. *)

val default_limits : limits
(** The default parser limits. *)

val of_json : ?limits:limits -> Yojson.Safe.t -> (dynamic, error) result
(** [of_json ?limits json] parses and validates a decoded [eth_signTypedData_v4]
    value. [types], [primaryType], [domain], and [message] are required, and the
    [EIP712Domain] type must be declared. Unknown fields are ignored; missing
    declared fields are errors. [max_depth] bounds both array and struct
    nesting, so a value that is already decoded cannot bypass the limit. Raises
    [Invalid_argument] when a limit is negative. *)

val of_string : ?limits:limits -> string -> (dynamic, error) result
(** [of_string ?limits text] parses the JSON text. [max_bytes] and [max_depth]
    are checked with a linear scan before Yojson allocates a document, and
    [max_depth] also bounds array and struct nesting after parsing, exactly as
    in {!of_json}. *)

val equal_domain : domain -> domain -> bool
(** Structural equality of the present domain fields. *)

val equal_dynamic : dynamic -> dynamic -> bool
(** [equal_dynamic left right] compares the domain separator, message hash, and
    final digest. *)

val pp_domain : Format.formatter -> domain -> unit
(** [pp_domain formatter domain] prints the present fields. *)

val pp_dynamic : Format.formatter -> dynamic -> unit
(** [pp_dynamic formatter dynamic] prints the three computed hashes. *)

val hash_dynamic : dynamic -> Hash.t
(** [hash_dynamic dynamic] is the final signing digest. It does not recompute
    the hash. *)

val domain_separator_dynamic : dynamic -> Hash.t
(** [domain_separator_dynamic dynamic] is the parsed domain separator. *)

val message_hash_dynamic : dynamic -> Hash.t
(** [message_hash_dynamic dynamic] is [hashStruct(primaryType, message)]. *)
