(** Typed JSON-RPC requests and their pure codecs.

    A request value carries the method name, the parameters, and the decoder for
    its result. Nothing here performs IO: [wei_eio] moves the encoded bytes, so
    every codec can be tested from recorded JSON without a network.

    The request type is a GADT, so the decoder for a request always has the
    request's result type. The constructors are public; build a request
    directly, or use {!at_block} to replace the block tag of a read. *)

module Envelope = Transaction
(** An alias for the envelope types that the RPC objects reuse, such as
    access-list entries and EIP-7702 authorizations. *)

(** The result of [eth_feeHistory]. *)
module Fee_history : sig
  type t = {
    oldest_block : Z.t;  (** The first block in the returned range. *)
    base_fee_per_gas : U256.t list;
        (** One base fee per block, plus the next block's base fee. *)
    gas_used_ratio : float list;  (** One ratio per block. *)
    reward : U256.t list list option;
        (** One list per block, one value per requested percentile. *)
  }

  val of_json : Yojson.Safe.t -> (t, string) result
  (** [of_json json] decodes a fee history result. *)

  val to_json : t -> Yojson.Safe.t
  (** [to_json history] is the JSON-RPC result shape. *)

  val equal : t -> t -> bool
  (** Structural equality. *)

  val pp : Format.formatter -> t -> unit
  (** [pp formatter history] prints a one-line diagnostic summary. *)
end

(** A transaction object from [eth_getTransactionByHash].

    This is the JSON-RPC object, not a {!Wei.Transaction.signed} envelope. It
    exposes the fields that a client needs to display or track a transaction. *)
module Transaction : sig
  type t = {
    hash : Hash.t;
    nonce : Z.t;
    block_hash : Hash.t option;  (** [None] while the transaction is pending. *)
    block_number : Z.t option;
    transaction_index : Z.t option;
    from : Address.t;
    to_ : Address.t option;  (** [None] for contract creation. *)
    value : U256.t;
    gas : Z.t;
    gas_price : Z.t option;
    max_fee_per_gas : Z.t option;
    max_priority_fee_per_gas : Z.t option;
    input : string;  (** The calldata or init code. *)
    type_ : Z.t;  (** The EIP-2718 type; legacy transactions report [0]. *)
    chain_id : Z.t option;
    v : Z.t option;
    r : U256.t option;
    s : U256.t option;
    y_parity : Z.t option;
    access_list : Envelope.access list;
    max_fee_per_blob_gas : Z.t option;
    blob_versioned_hashes : Hash.t list;
    authorization_list : Envelope.authorization list;
  }

  val of_json : Yojson.Safe.t -> (t, string) result
  (** [of_json json] decodes a transaction object. *)

  val to_json : t -> Yojson.Safe.t
  (** [to_json transaction] is the JSON-RPC object shape. *)

  val equal : t -> t -> bool
  (** Structural equality. *)

  val pp : Format.formatter -> t -> unit
  (** [pp formatter transaction] prints a one-line diagnostic summary. *)
end

(** The call object used by [eth_call] and [eth_estimateGas]. *)
module Call : sig
  type t = {
    from : Address.t option;
    to_ : Address.t option;
    gas : Z.t option;
    gas_price : Z.t option;
    max_fee_per_gas : Z.t option;
    max_priority_fee_per_gas : Z.t option;
    value : U256.t option;
    data : string option;
    nonce : Z.t option;
    access_list : Envelope.access list;
    authorization_list : Envelope.authorization list;
    chain_id : Z.t option;
  }

  val make :
    ?from:Address.t ->
    ?to_:Address.t ->
    ?gas:Z.t ->
    ?gas_price:Z.t ->
    ?max_fee_per_gas:Z.t ->
    ?max_priority_fee_per_gas:Z.t ->
    ?value:U256.t ->
    ?data:string ->
    ?nonce:Z.t ->
    ?access_list:Envelope.access list ->
    ?authorization_list:Envelope.authorization list ->
    ?chain_id:Z.t ->
    unit ->
    t
  (** [make ... ()] builds a call; omitted fields are [None] or an empty list.
  *)

  val to_json : t -> Yojson.Safe.t
  (** [to_json call] is the JSON-RPC call object. *)

  val equal : t -> t -> bool
  (** Structural equality. *)

  val pp : Format.formatter -> t -> unit
  (** [pp formatter call] prints a one-line diagnostic summary. *)
end

(** A typed JSON-RPC request. *)
type _ request =
  | Chain_id : Z.t request  (** [eth_chainId]. *)
  | Block_number : Z.t request  (** [eth_blockNumber]. *)
  | Balance : { address : Address.t; block : Block.tag } -> U256.t request
      (** [eth_getBalance]. *)
  | Nonce : { address : Address.t; block : Block.tag } -> Z.t request
      (** [eth_getTransactionCount]. *)
  | Gas_price : Z.t request  (** [eth_gasPrice]. *)
  | Fee_history : {
      block_count : Z.t;
      newest_block : Block.tag;
      reward_percentiles : float list;
    }
      -> Fee_history.t request  (** [eth_feeHistory]. *)
  | Call : { call : Call.t; block : Block.tag } -> string request
      (** [eth_call]. The result is the returned bytes. *)
  | Estimate_gas : { call : Call.t; block : Block.tag option } -> Z.t request
      (** [eth_estimateGas]. *)
  | Send_raw_transaction : string -> Hash.t request
      (** [eth_sendRawTransaction]. The result is the transaction hash. *)
  | Transaction_by_hash : Hash.t -> Transaction.t option request
      (** [eth_getTransactionByHash]. *)
  | Receipt_by_hash : Hash.t -> Receipt.t option request
      (** [eth_getTransactionReceipt]. *)
  | Logs : Log.filter -> Log.t list request  (** [eth_getLogs]. *)
  | Subscribe : Subscription.kind -> string request
      (** [eth_subscribe]. The result is the subscription id. *)
  | Unsubscribe : string -> bool request
      (** [eth_unsubscribe]. The result is the node's acknowledgement. *)
  | Block_by_number : { number : Block.tag } -> Block.t option request
      (** [eth_getBlockByNumber] with transaction hashes. *)
  | Block_by_hash : { hash : Hash.t } -> Block.t option request
      (** [eth_getBlockByHash] with transaction hashes. *)

val method_ : 'a request -> string
(** [method_ request] is the JSON-RPC method name. *)

val params : 'a request -> Yojson.Safe.t list
(** [params request] is the JSON-RPC parameter list. *)

val encode : id:int -> 'a request -> Yojson.Safe.t
(** [encode ~id request] is a complete JSON-RPC request object with the
    [jsonrpc], [id], [method], and [params] fields. *)

val decode : 'a request -> Yojson.Safe.t -> ('a, Error.t) result
(** [decode request result] decodes the [result] member of a response. *)

val decode_response :
  id:int -> 'a request -> Yojson.Safe.t -> ('a, Error.t) result
(** [decode_response ~id request json] decodes a complete JSON-RPC response.

    It checks the id and maps a JSON-RPC error object to {!Error.Rpc}. For
    [eth_call] and [eth_estimateGas], a revert payload in [error.data] is
    classified as {!Error.Reverted} using {!Abi.decode_revert}. *)

val at_block : Block.tag -> 'a request -> 'a request
(** [at_block tag request] replaces the block tag of a state read. It affects
    {!Balance}, {!Nonce}, {!module-Call}, and {!Estimate_gas}; other requests
    are returned unchanged. *)

module State_block : sig
  (** A block selector for the state-read family. Tags, including numbered
      blocks, use the usual string encoding. Hashes use an EIP-1898 object. *)
  type t =
    | Tag of Block.tag
    | Hash of { hash : Hash.t; require_canonical : bool option }

  val by_hash : ?require_canonical:bool -> Hash.t -> t
  (** [by_hash hash] omits [requireCanonical]. An explicit Boolean is sent
      unchanged. Omission and [false] permit the node to serve retained
      noncanonical state. [true] checks canonicality in that node's view at
      evaluation time. State availability depends on the node. *)
end

(** A typed state read. Its selector is supplied separately. *)
type _ state_read =
  | Read_call : Call.t -> string state_read
      (** [eth_call], returning raw bytes. *)
  | Read_balance : Address.t -> U256.t state_read  (** [eth_getBalance]. *)
  | Read_nonce : Address.t -> Z.t state_read  (** [eth_getTransactionCount]. *)
  | Read_code : Address.t -> string state_read
      (** [eth_getCode], returning raw code bytes. *)
  | Read_storage : { address : Address.t; slot : U256.t } -> U256.t state_read
      (** [eth_getStorageAt]. Supply the derived slot as a quantity. The result
          is a 32-byte DATA word interpreted as an unsigned big-endian integer.
      *)

val encode_state :
  id:int -> block:State_block.t -> 'a state_read -> Yojson.Safe.t
(** Encode a complete JSON-RPC request with an explicit block selector. *)

val decode_state_response :
  id:int ->
  block:State_block.t ->
  'a state_read ->
  Yojson.Safe.t ->
  ('a, Error.t) result
(** Decode a complete response using the same request id and selector. All five
    reads require a non-null result. For a hash-selected call, code [3] with
    valid revert DATA yields {!Error.Reverted}. Tag-selected calls use the
    legacy {!decode_response} revert policy. Other RPC errors retain the
    endpoint's code, message and recognized data. *)
