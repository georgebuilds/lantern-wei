(** Contract ABI JSON parsing.

    The parser accepts the JSON array emitted by solc, Foundry, and Hardhat.
    Unknown fields such as [internalType] are ignored, because they do not
    change the canonical signature. Every field that does change it is validated
    and canonicalized: [uint] becomes [uint256], tuple components are checked,
    array suffixes must be well formed, and every entry kind is parsed.

    Parsing is bounded before Yojson allocates a document: input size, nesting
    depth, entry count, and total parameter count all have configurable limits.
*)

(** Function state mutability. *)
type mutability =
  | Pure  (** No state read or write. *)
  | View  (** Reads state. *)
  | Nonpayable  (** Writes state and rejects value. *)
  | Payable  (** Writes state and accepts value. *)

type param = {
  name : string;  (** The Solidity name, or [""] when unnamed. *)
  type_ : string;
      (** The canonical type such as [uint256], [tuple[2][]], or [bytes32]. *)
  components : param list;  (** Tuple components; empty for non-tuple types. *)
  indexed : bool;  (** Event indexing flag; always [false] elsewhere. *)
}
(** One parameter or return value. [type_] is canonical, for example [uint256],
    [tuple[2][]], or [bytes32]. [components] is non-empty only for a tuple type.
*)

type function_ = {
  name : string;  (** The Solidity function name. *)
  inputs : param list;  (** Argument parameters. *)
  outputs : param list;  (** Return parameters. *)
  state_mutability : mutability;  (** The declared or legacy mutability. *)
}
(** A function entry. *)

type event = {
  name : string;  (** The Solidity event name. *)
  inputs : param list;  (** Event parameters, with indexed flags. *)
  anonymous : bool;  (** Whether topic zero is omitted. *)
}
(** An event entry. *)

type custom_error = {
  name : string;  (** The Solidity error name. *)
  inputs : param list;  (** Error parameters. *)
}
(** A custom error entry. *)

type constructor = {
  inputs : param list;  (** Constructor parameters. *)
  state_mutability : mutability;  (** The declared mutability. *)
}
(** A constructor entry. *)

(** One contract ABI entry. *)
type entry =
  | Function of function_
  | Event of event
  | Custom_error of custom_error
  | Constructor of constructor
  | Fallback of mutability
  | Receive of mutability

type contract = { entries : entry list  (** Entries in source order. *) }
(** A parsed contract ABI. *)

(** The reason an ABI was rejected. *)
type parse_error =
  | Invalid_json of string  (** Yojson rejected the document. *)
  | Too_large  (** The input exceeds [limits.max_bytes]. *)
  | Too_deep  (** The JSON nesting exceeds [limits.max_depth]. *)
  | Too_many_entries  (** The ABI has more than [limits.max_entries] entries. *)
  | Too_many_params
      (** The ABI has more than [limits.max_params] parameters. *)
  | Invalid_entry of { index : int; reason : string }
  | Invalid_parameter of { path : string; reason : string }

val pp_error : Format.formatter -> parse_error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

type limits = {
  max_bytes : int;  (** Maximum input size. The default is 1 MiB. *)
  max_entries : int;  (** Maximum top-level entries. The default is 4096. *)
  max_params : int;
      (** Maximum parameters and components across the whole ABI. The default is
          8192. *)
  max_array_length : int;
      (** Maximum declared fixed-array length. The default is 1,000,000. *)
  max_depth : int;  (** Maximum JSON nesting. The default is 32. *)
}
(** Parser limits. *)

val default_limits : limits
(** The default parser limits. *)

val of_string : ?limits:limits -> string -> (contract, parse_error) result
(** [of_string ?limits text] parses a contract ABI. Raises [Invalid_argument]
    when a limit is negative. *)

val of_json : ?limits:limits -> Yojson.Safe.t -> (contract, parse_error) result
(** [of_json ?limits json] parses an already-decoded JSON value, applying the
    same semantic checks as {!of_string}. The depth limit was only enforceable
    on the textual form, so a caller that decodes JSON itself should apply its
    own depth limit first. *)

val canonical_of_param : param -> string
(** [canonical_of_param param] expands tuple components into the canonical
    signature form, preserving array suffixes. *)

val signature : function_ -> string
(** [signature function_] is the canonical function signature. *)

val selector : function_ -> string
(** [selector function_] is the four-byte function selector. *)

val selector_hex : function_ -> string
(** [selector_hex function_] is {!selector} as [0x]-prefixed hex. *)

val event_signature : event -> string
(** [event_signature event] is the canonical event signature. *)

val event_topic : event -> Hash.t
(** [event_topic event] is the topic zero hash. *)

val error_signature : custom_error -> string
(** [error_signature error] is the canonical custom error signature. *)

val error_selector : custom_error -> string
(** [error_selector error] is the four-byte custom error selector. *)

val state_mutability : mutability -> string
(** [state_mutability value] is the JSON spelling, such as [nonpayable]. *)

val find_functions : contract -> string -> function_ list
(** [find_functions contract name] returns every overload with this name. *)

val find_events : contract -> string -> event list
(** [find_events contract name] returns every event with this name. *)

val find_errors : contract -> string -> custom_error list
(** [find_errors contract name] returns every custom error with this name. *)

val constructors : contract -> constructor list
(** [constructors contract] returns every constructor entry. *)

val equal_mutability : mutability -> mutability -> bool
(** Structural equality of state mutability. *)

val pp_mutability : Format.formatter -> mutability -> unit
(** [pp_mutability formatter value] prints the JSON spelling. *)

val equal_param : param -> param -> bool
(** Structural equality, including nested tuple components. *)

val equal_function : function_ -> function_ -> bool
(** Structural equality. *)

val equal_event : event -> event -> bool
(** Structural equality. *)

val equal_custom_error : custom_error -> custom_error -> bool
(** Structural equality. *)

val equal_constructor : constructor -> constructor -> bool
(** Structural equality. *)

val equal_entry : entry -> entry -> bool
(** Structural equality. *)

val equal_contract : contract -> contract -> bool
(** Structural equality of every entry in order. *)

val pp_param : Format.formatter -> param -> unit
(** [pp_param formatter param] prints the canonical type and name. *)

val pp_params : Format.formatter -> param list -> unit
(** [pp_params formatter params] prints a comma-separated parameter list. *)

val pp_entry : Format.formatter -> entry -> unit
(** [pp_entry formatter entry] prints a one-line entry summary. *)

val pp_contract : Format.formatter -> contract -> unit
(** [pp_contract formatter contract] prints one entry per line. *)
