open Wei

(** TypeScript ABI emission.

    The emitter writes the ABI array as a [const], so viem infers the function
    and event types from it. It does not emit its own TypeScript types; that
    keeps the output small and correct when viem changes. *)

type options = {
  name : string;  (** The constant prefix, such as [erc20]. *)
  addresses : (Z.t * Address.t) list;
      (** Optional chain-id to address entries. *)
}

val default_options : string -> options
(** [default_options name] emits no address map. *)

val generate : options -> Abi_source.t -> (string, Bindgen_error.t) result
(** [generate options source] is the TypeScript module text.

    The output starts with a generated-file comment, contains
    [export const <name>Abi = [...] as const], and, when addresses are supplied,
    [export const <name>Address = {...} as const]. It is deterministic. *)
