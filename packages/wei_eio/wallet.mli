open Wei

(** The write pipeline for one signer address.

    A wallet combines a provider, a signer callback, and a {!Nonce.t}. It does
    not implement a keystore, KMS, or hardware signer; the caller supplies the
    signing function. Local key, keystore, and KMS implementations are M5.

    {b One process only.} The nonce manager is safe inside one process. Several
    processes that share one key need external coordination. *)

type signer = {
  address : Address.t;  (** The account that signs. *)
  sign : Transaction.unsigned -> (Signature.t, Error.t) result;
      (** The signing callback. It must return a low-s signature over
          {!Wei.Transaction.signing_hash}. *)
}

type t
(** A wallet. *)

val create : ?nonces:Nonce.t -> Provider_core.t -> signer -> t
(** [create ?nonces provider signer] uses a fresh nonce manager unless one is
    supplied. Share one {!Nonce.t} between wallets that use the same provider
    and process. *)

val address : t -> Address.t
(** [address wallet] is the signer address. *)

val nonce : t -> (U256.t, Error.t) result
(** [nonce wallet] resynchronizes the local nonce from the pending nonce. *)

val write :
  t ->
  ?gas:U256.t ->
  ?gas_price:U256.t ->
  ([< `Nonpayable | `Payable ], 'a) Call.t ->
  (Hash.t, Error.t) result
(** [write wallet ?gas ?gas_price call] reserves a nonce, estimates the gas when
    it is not supplied, reads [eth_gasPrice] when it is not supplied, builds a
    legacy EIP-155 transaction, signs it, and submits it. The value is zero.

    The call must be `` `Nonpayable `` or `` `Payable ``; a view or pure call is
    a compile error. Use {!write_payable} to send ether. *)

val write_payable :
  t ->
  value:U256.t ->
  ?gas:U256.t ->
  ?gas_price:U256.t ->
  ([ `Payable ], 'a) Call.t ->
  (Hash.t, Error.t) result
(** [write_payable wallet ~value ?gas ?gas_price call] is {!write} with a
    non-zero value allowed. The call must be `` `Payable ``, so a non-payable
    function is a compile error. *)

val write_builder :
  t ->
  build:(nonce:U256.t -> (Transaction.unsigned, Error.t) result) ->
  (Transaction.signed * Hash.t, Error.t) result
(** [write_builder wallet ~build] reserves the next nonce, calls [build ~nonce],
    validates the unsigned envelope for signing against the provider chain id,
    signs the transaction, and submits its raw encoding. The result is the
    signed transaction and the hash reported by the node.

    This is the low-level escape hatch for transaction types that a typed call
    does not build. The build function is called again with a new nonce after a
    nonce error, so it must be cheap and side-effect free. The nonce is not
    consumed when preflight validation, the builder, the signer, or the node
    fails. A resubmission that the node reports as already known is treated as
    success. *)
