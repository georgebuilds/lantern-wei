(** Shared contract codecs, configuration, Sign-In with Ethereum, and the event
    indexer for the Camavel overlay. *)

module Contracts = Contracts
(** Contract codecs for Wei values. *)

module Config = Config
(** Environment configuration and startup checks. *)

module Siwe = Siwe
(** Sign-In with Ethereum sessions. *)

module Indexer = Indexer
(** Durable event indexing. *)
