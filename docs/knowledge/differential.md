---
type: "architecture"
title: "Anvil Differential Suite"
description: "Local-node differential tests and the CI job that runs them."
tags: ["testing", "anvil", "differential", "m4"]
status: "stable"
---

# Anvil Differential Suite

`packages/wei_eio/test/test_anvil.ml` runs the Eio provider against a local
Anvil. It is a differential check: the same requests are decoded from a real
node's JSON, not only from recorded fixtures.

## Gating

The suite starts Anvil when `ANVIL_BIN` names a binary or `anvil` is on `PATH`.
It accepts `WEI_ANVIL_URL` to reuse an already running node. Without either, it
prints a skip notice and exits successfully, so `dune runtest` remains usable
on a machine without Foundry.

When it starts a node, it binds a free loopback port, runs
`anvil --host 127.0.0.1 --port <port> --chain-id 31337 --silent`, waits for the
port, and sends `SIGTERM` in a `Fun.protect` finalizer.

## Coverage

| Check | Method |
| --- | --- |
| Chain id and head | `eth_chainId`, `eth_blockNumber` |
| Balance | `eth_getBalance` for the first default account |
| Fee history | `eth_feeHistory` |
| Contract call | `anvil_setCode` with a runtime that returns 42, then `eth_call` |
| Multicall3 | `anvil_setCode` of the canonical runtime, then `aggregate3` |
| `aggregate3Value` | the same runtime with a zero-value call |
| Block reads | by number and by hash |
| Pinned canonical history | Compare the five raw and typed EIP-1898 results across three canonical heights and check unknown-hash failures |
| Receipt | `eth_sendTransaction` from an unlocked Anvil account, then `wait_for_receipt` |
| Logs | a runtime that emits `LOG0`, then `eth_getLogs` |
| Generated balance | `WeiTestToken.balance_of` through `Provider.read` |
| Generated transfer | `WeiTestToken.transfer` through `Wallet.write`, signed by the Anvil key |
| Generated log | `WeiTestToken.Transfer.filter` and `decode` after the transfer |
| Generated revert | `eth_call` of an over-balance transfer, then `decode_error` into `Insufficient_balance` |
| Type 0 (legacy) | `Wallet.write_builder` submits a signed EIP-155 transfer; the test compares the node transaction, hash, sender, and receipt |
| Type 1 (EIP-2930) | The same flow with an access-list entry, including the node's `accessList` |
| Type 2 (EIP-1559) | The same flow with max fee and priority fee fields |
| Type 4 (EIP-7702) | The same flow with a delegated authorization signed by a second Anvil account |

The generated-binding cases deploy `WeiTestToken` from its committed creation
bytecode and source. The M5 keystore and KMS signer interfaces are not
exercised here; the transfer uses the first Anvil account key directly.

`anvil_setCode` and the unlocked `eth_sendTransaction` are test node features,
not signer paths.

The canonical Multicall3 runtime is vendored in
`packages/wei_eio/test/fixtures/multicall3_runtime.hex` with its MIT source
note. It is installed at the canonical address with `anvil_setCode`, which
keeps the differential suite independent of a deployment transaction.

## CI

The `anvil` job installs Foundry with `foundry-rs/foundry-toolchain`, installs
the OCaml dependencies, builds the packages, and runs the test executable
against a fresh loopback node to exercise the local-only pinned-history case.
The installed RPC check replays recorded Geth
retained-orphan responses in the build matrix and the oldest-dependencies
job. [State-read conformance evidence](conformance.md)

The oldest-dependencies job pins the Eio 1.6, cohttp-eio 6.0.0, tls 2.0.1,
tls-eio 2.0.1, ca-certs 1.0.1, domain-name 0.4.1, and mirage-crypto-rng 1.2.0
lower bounds.

The same suite was run locally on the OCaml 5.5.2 switch and on the OCaml 5.2
lower switch with those pins. Both runs passed all cases, including the generated-binding cases.
