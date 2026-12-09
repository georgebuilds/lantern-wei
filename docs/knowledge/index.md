---
okf_version: "0.3"
title: "lantern-wei Knowledge Bundle"
description: "Architecture decisions for the wei Ethereum packages."
x-knopher:
  require_version: "0.3"
  require_root_fields: [title, description]
  require_fields: [title, tags]
  require_extension_prefix: true
  check_orphans: true
  check_index_coverage: true
  fail_on_unresolved: true
---

# lantern-wei Knowledge Bundle

- [Activity Log](log.md)

## Concepts

- [Package Boundaries](package-boundaries.md)
- [M1 Core Primitives](core-primitives.md)
- [Pre-M2 Hardening](hardening.md)
- [Typed ABI Codec](abi.md)
- [ABI JSON and Contract Descriptions](abi-json.md)
- [Transactions and Signatures](transactions.md)
- [EIP-191 and EIP-712 Messages](messages.md)
- [SIWE Messages](siwe.md)
- [Signers](signers.md)
- [RPC Types and Multicall](rpc.md)
- [Eio Transports](transport.md)
- [WebSocket Client](websocket.md)
- [Provider, Nonce Manager, and Wallet](provider.md)
- [Polling Watchers](watchers.md)
- [Conformance Fixtures](conformance.md)
- [Decoder Fuzzing](fuzzing.md)
- [Anvil Differential Suite](differential.md)
- [ocaml-evm Crosscheck](crosscheck.md)
- [Typed Bindings, Events, and TypeScript](bindings.md)
- [Camavel Overlay](camavel-overlay.md)
- [Example Token Balance Application](example-app.md)

## Process

- [Release Gates](release-gates.md)
