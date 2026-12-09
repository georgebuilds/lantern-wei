(** A contract handle.

    A handle is a target address. Generated bindings wrap one to associate the
    address with the contract's typed functions, events, and errors. *)

type t

val at : Address.t -> t
(** [at address] is a handle for the contract at [address]. *)

val address : t -> Address.t
(** [address handle] is the target address. *)

val equal : t -> t -> bool
(** Structural equality of the target addresses. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter handle] prints the target address. *)
