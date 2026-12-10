open Wei

(** Errors reported by the binding generator. *)

(** A generator error. *)
type t =
  | Io of { path : string; message : string }
  | Json of { path : string; message : string }
  | Abi of { path : string; error : Abi_json.parse_error }
  | Shape of { path : string; message : string }
  | Generate of string

val pp : Format.formatter -> t -> unit
(** [pp formatter error] prints a diagnostic message. *)

val message : t -> string
(** [message error] is the same diagnostic as [pp], as a string. *)
