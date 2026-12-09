(** Eio transports, provider, and wallet for {!Wei}. *)

module Error = Wei.Error
(** Re-export of {!Wei.Error}. *)

module Rpc = Wei.Rpc
(** Re-export of {!Wei.Rpc}. *)

module Transport = Transport
(** HTTP, fallback, retry, and mock transports. *)

module Provider = Provider
(** Typed JSON-RPC provider with chain id checks and receipt polling. *)

module Nonce = Nonce
(** Per-address nonce manager. *)

module Wallet = Wallet
(** Write pipeline with a caller-provided signer. *)

module Watch = Watch
(** Polling block and log watchers with reorg detection. *)
