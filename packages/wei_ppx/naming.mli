(** Identifier naming rules for generated code. *)

val snake : string -> string
(** [snake name] converts a Solidity identifier to lower snake case. An acronym
    stays together, so [DOMAIN_SEPARATOR] becomes [domain_separator] and [ERC20]
    becomes [erc20]. *)

val value_name : string -> string
(** [value_name name] is {!snake} with a trailing underscore when the result is
    an OCaml keyword. *)

val field_name : string -> string
(** [field_name name] is {!value_name}, or [arg] when the name is empty or a
    lone underscore. *)

val module_name : string -> string
(** [module_name name] is the capitalized value name. It never shadows the
    modules that generated code uses: [Wei] and [Stdlib] gain an [_event]
    suffix. *)

val constructor_name : string -> string
(** [constructor_name name] is {!snake} with its first letter capitalized. *)

val is_keyword : string -> bool
(** [is_keyword name] is [true] for an OCaml keyword or a predefined operator
    that cannot be used as a value name. *)

val is_solidity_identifier : string -> bool
(** [is_solidity_identifier name] is [true] when [name] matches the Solidity
    identifier grammar [[A-Za-z_$][A-Za-z0-9_$]*]. *)
