open Wei

(** The Eio JSON-RPC provider.

    A provider owns one transport, a request id counter, and the chain id read
    at startup. It keeps the typed requests from {!Wei.Rpc}; the caller never
    assembles JSON by hand.

    {!create} checks the endpoint's chain id at startup, so a provider cannot be
    used against the wrong network by accident. *)

type t

val create : ?chain_id:Z.t -> Transport.t -> (t, Error.t) result
(** [create ?chain_id transport] reads [eth_chainId] and compares it with
    [chain_id] when one is given. A mismatch is returned as {!Error.Decode}. *)

val request : t -> 'a Rpc.request -> ('a, Error.t) result
(** [request provider request] sends one JSON-RPC request and decodes the
    response. A resent [eth_sendRawTransaction] that the node reports as already
    known is treated as success, with the transaction hash computed from the raw
    bytes. *)

val request_at : t -> ?block:Block.tag -> 'a Rpc.request -> ('a, Error.t) result
(** [request_at provider ?block request] is {!request} with the block tag
    replaced on the requests that have one. Other requests are unchanged. *)

val request_state :
  t -> block:Rpc.State_block.t -> 'a Rpc.state_read -> ('a, Error.t) result
(** Send a state read at the supplied block. Transport retries and fallback
    replay the same request, including its selector. An [Ok] body from the
    transport goes directly to decoding and ends transport fallback. *)

val read :
  t ->
  ?block:Block.tag ->
  ([< `View | `Pure ], 'a) Call.t ->
  ('a, Error.t) result
(** [read provider ?block call] encodes a typed contract call, sends it with
    [eth_call], and decodes the returned bytes.

    Only `` `View `` and `` `Pure `` calls are accepted, so a state-changing
    call is a compile error. An encoding failure is returned as {!Error.Encode};
    a return-data decoding failure is {!Error.Decode}; a node revert is
    {!Error.Reverted}. *)

val multicall : t -> ?block:Block.tag -> 'a Multicall.t -> ('a, Error.t) result
(** [multicall provider ?block tree] encodes the Multicall3 batch, calls the
    canonical contract with [eth_call], and decodes the results. A failed
    sub-call becomes {!Error.Reverted}. *)

val wait_for_receipt :
  t ->
  clock:_ Eio.Time.clock ->
  ?confirmations:int ->
  ?poll_interval_s:float ->
  ?timeout_s:float ->
  Hash.t ->
  (Receipt.t, Error.t) result
(** [wait_for_receipt provider hash] polls [eth_getTransactionReceipt] until the
    transaction is mined. [confirmations] defaults to 1; a larger value waits
    until the head is at least [receipt.block_number + confirmations - 1].
    [poll_interval_s] defaults to 1.0 s. [timeout_s] covers polling and its RPC
    calls. Expiry returns a transport {!Error.Timeout}. A retryable transport
    error is retried within the same deadline. Interrupting an in-flight call
    requires a transport that cooperates with Eio cancellation. *)

val chain_id : t -> Z.t
(** [chain_id provider] is the chain id observed at startup. *)
