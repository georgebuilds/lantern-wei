val env_int : string -> int -> int
(** [env_int name default] reads an integer from the environment. *)

val env_float : string -> float -> float
(** [env_float name default] reads a number from the environment. *)

val run : seed:int -> seconds:float -> unit
(** [run ~seed ~seconds] fuzzes every public decoder for a CPU-time budget. *)
