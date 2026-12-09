(** Blocks and block tags.

    A block tag identifies a position on the chain for methods that read state.
    A block value in this module is a header plus the transaction hashes in the
    block; full transaction objects are a later milestone. *)

type tag =
  | Earliest
  | Latest
  | Pending
  | Safe
  | Finalized
  | Number of Z.t
      (** A concrete block number. It must be non-negative when encoded. *)

type header = {
  number : Z.t;  (** The block number. *)
  hash : Hash.t;  (** The block hash. *)
  parent_hash : Hash.t;  (** The parent block hash. *)
  timestamp : Z.t;  (** The Unix timestamp in seconds. *)
  gas_limit : Z.t;  (** The block gas limit. *)
  gas_used : Z.t;  (** The gas used by the block. *)
  base_fee_per_gas : U256.t option;
      (** The EIP-1559 base fee, absent before London. *)
  miner : Address.t;  (** The coinbase or fee recipient. *)
  state_root : Hash.t;
  transactions_root : Hash.t;
  receipts_root : Hash.t;
  logs_bloom : string;  (** The 256-byte bloom filter. *)
  difficulty : U256.t;
  mix_hash : Hash.t;
      (** The proof-of-work mix hash or post-merge prevRandao. *)
  nonce : string;  (** The 8-byte proof-of-work nonce. *)
  extra_data : string;
  size : Z.t option;  (** The encoded block size, when the node reports it. *)
  total_difficulty : U256.t option;
  blob_gas_used : Z.t option;  (** EIP-4844 blob gas used. *)
  excess_blob_gas : Z.t option;  (** EIP-4844 excess blob gas. *)
  parent_beacon_block_root : Hash.t option;  (** EIP-4788. *)
  requests_hash : Hash.t option;  (** EIP-7685. *)
  withdrawals_root : Hash.t option;  (** EIP-4895. *)
}
(** The header fields that are useful to a client. Unknown JSON fields are
    ignored. *)

type t = {
  header : header;
  transaction_hashes : Hash.t list;
      (** Transaction hashes. This module does not decode full transaction
          objects; request a block with [include_transactions = false]. *)
}
(** A block with transaction hashes. *)

val encode_tag : tag -> string
(** [encode_tag tag] is the JSON-RPC string for [tag]. Raises [Invalid_argument]
    when a [Number] is negative. *)

val decode_tag : string -> (tag, string) result
(** [decode_tag text] parses [earliest], [latest], [pending], [safe],
    [finalized], or a hexadecimal quantity. *)

val header_of_json : Yojson.Safe.t -> (header, string) result
(** [header_of_json json] decodes a block header. It requires the standard
    fields and tolerates unknown ones. *)

val of_json : Yojson.Safe.t -> (t, string) result
(** [of_json json] decodes a block with transaction hashes. A block that
    contains full transaction objects is rejected with a clear reason. *)

val to_json : t -> Yojson.Safe.t
(** [to_json block] is the JSON-RPC block shape with transaction hashes. *)

val equal : t -> t -> bool
(** Structural equality. *)

val equal_tag : tag -> tag -> bool
(** [equal_tag left right] is [true] when the tags are the same position. *)

val pp : Format.formatter -> t -> unit
(** [pp formatter block] prints a one-line diagnostic summary. *)

val pp_tag : Format.formatter -> tag -> unit
(** [pp_tag formatter tag] prints the tag. *)
