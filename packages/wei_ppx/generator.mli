(** Typed OCaml binding generation from a parsed contract ABI. *)

type options = {
  module_name : string;  (** OCaml module and file base name, such as [erc20]. *)
}

val default_options : string -> options
(** [default_options module_name] uses [module_name] as the OCaml module and
    file base name. *)

val generate :
  options -> Abi_source.t -> (string * string, Bindgen_error.t) result
(** [generate options source] is [(implementation, interface)] as OCaml source.

    The implementation and interface are deterministic: the same ABI and module
    name produce byte-identical output. *)
