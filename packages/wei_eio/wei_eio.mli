(** Eio transports, provider, and wallet for {!Wei}. *)

module Error = Wei.Error
(** Re-export of {!Wei.Error}. *)

module Rpc = Wei.Rpc
(** Re-export of {!Wei.Rpc}. *)

module Provider_core = Provider_core
(** The provider implementation that {!Provider} re-exports. It is named here so
    that {!Wallet.create} has a stable provider type. Use {!Provider}. *)

module Transport = Transport
(** HTTP, fallback, retry, and mock transports. *)

module Provider = Provider
(** Typed JSON-RPC provider, typed reads, and the write helpers. *)

module Nonce = Nonce
(** Per-address nonce manager. *)

module Wallet = Wallet
(** Write pipeline with a caller-provided signer. *)

module Watch = Watch
(** Polling block and log watchers with reorg detection. *)

module Eip1271 = Eip1271
(** EIP-1271 smart-account signature verification. *)

module Siwe = Siwe
(** EIP-4361 challenge verification for a server session. *)

module Reorg = Reorg
(** Reorganization detection for an indexed chain position. *)
