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

val create : ?nonces:Nonce.t -> Provider.t -> signer -> t
(** [create ?nonces provider signer] uses a fresh nonce manager unless one is
    supplied. Share one {!Nonce.t} between wallets that use the same provider
    and process. *)

val address : t -> Address.t
(** [address wallet] is the signer address. *)

val nonce : t -> (U256.t, Error.t) result
(** [nonce wallet] resynchronizes the local nonce from the pending nonce. *)

val write :
  t ->
  build:(nonce:U256.t -> (Transaction.unsigned, Error.t) result) ->
  (Transaction.signed * Hash.t, Error.t) result
(** [write wallet ~build] reserves the next nonce, calls [build ~nonce], signs
    the transaction, and submits its raw encoding. The result is the signed
    transaction and the hash reported by the node.

    The build function is called again with a new nonce after a nonce error, so
    it must be cheap and side-effect free. The nonce is not consumed when the
    builder, the signer, or the node fails. A resubmission that the node reports
    as already known is treated as success. *)
