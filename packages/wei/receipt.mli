(** Transaction receipts. *)

type status =
  | Success  (** The transaction executed successfully. *)
  | Failure  (** The transaction reverted. *)
  | Unknown of Z.t
      (** A status value other than [0] or [1], or a pre-Byzantium receipt that
          carries a state root instead of a status. *)

type t = {
  transaction_hash : Hash.t;
  transaction_index : Z.t;
  block_hash : Hash.t;
  block_number : Z.t;
  from : Address.t;
  to_ : Address.t option;  (** [None] for contract creation. *)
  cumulative_gas_used : Z.t;
  gas_used : Z.t;
  effective_gas_price : Z.t option;
  contract_address : Address.t option;
  logs : Log.t list;
  logs_bloom : string;  (** The 256-byte bloom filter. *)
  status : status;
  type_ : Z.t option;  (** The EIP-2718 type, when reported. *)
  root : Hash.t option;  (** The pre-Byzantium post-state root. *)
}
(** One transaction receipt. *)

val succeeded : t -> bool
(** [succeeded receipt] is [true] only when {!type-status} is {!Success}. *)

val of_json : Yojson.Safe.t -> (t, string) result
(** [of_json json] decodes a receipt. *)

val to_json : t -> Yojson.Safe.t
(** [to_json receipt] is the JSON-RPC receipt shape. *)

val equal : t -> t -> bool
(** Structural equality. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter receipt] prints a one-line diagnostic summary. *)
