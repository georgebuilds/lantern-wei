---
type: "architecture"
title: "Provider, Nonce Manager, and Wallet"
description: "Chain-checked provider, typed calls, receipt polling, and the write pipeline."
tags: ["architecture", "provider", "wallet", "nonce", "m3"]
status: "stable"
---

# Provider, Nonce Manager, and Wallet

`Wei_eio.Provider` and `Wei_eio.Wallet` are the Eio side of M3. They use the
typed requests from `Wei.Rpc`, so no JSON is assembled by hand.

## Provider

```ocaml
Provider.create : ?chain_id:Z.t -> Transport.t -> (t, Error.t) result
Provider.request : t -> 'a Rpc.request -> ('a, Error.t) result
Provider.request_at : t -> ?block:Block.tag -> 'a Rpc.request -> ('a, Error.t) result
Provider.request_state : t -> block:Rpc.State_block.t -> 'a Rpc.state_read -> ('a, Error.t) result
Provider.read : t -> ?block:Block.tag -> ([< `View | `Pure ], 'a) Call.t -> ('a, Error.t) result
Provider.multicall : t -> ?block:Block.tag -> 'a Multicall.t -> ('a, Error.t) result
Provider.wait_for_receipt : t -> clock:_ Eio.Time.clock -> ... -> Hash.t -> (Receipt.t, Error.t) result
```

`create` sends `eth_chainId` to every underlying endpoint and requires one
chain id. `Transport.endpoints` sees through a retry wrapper and flattens a
fallback, so a provider cannot start against a mixed set of endpoints. A
mismatch is `Error.Decode`, and a failed endpoint fails startup. The provider
keeps one transport and an atomic request id counter.

`request_at` is `request` with the block tag replaced on the requests that have one.
It affects `eth_getBalance`, `eth_getTransactionCount`, `eth_call`, and
`eth_estimateGas`. Other requests are unchanged.

Use `request_state` to send a [typed state read](rpc.md) with a mandatory
selector.

```ocaml
let code_at provider block_hash address =
  let block = Wei.Rpc.State_block.by_hash ~require_canonical:true block_hash in
  Wei_eio.Provider.request_state provider ~block (Wei.Rpc.Read_code address)
```

Omitted or false canonicality permits the endpoint to serve retained orphan
state. True asks it to check canonicality in its own view at evaluation time.
Availability depends on method support and retained state. Chain ID checks do
not synchronize views across endpoints, and successful results supply no
independent proof of block selection or finality.

Retry and fallback reuse the complete serialized request, including the id,
hash and canonicality field. Retry handles retryable transport failures.
Fallback advances on transport errors, including a non-2xx HTTP response, an
oversized response or a timeout while reading the body. Once `Transport.send`
returns `Ok body`, decoding starts and fallback ends, including for RPC errors,
reverts, malformed JSON, mismatched ids and null results. A non-2xx HTTP
response is handled as a transport failure even if its body contains a
JSON-RPC error.

`multicall` encodes the applicative tree, calls the canonical Multicall3
address with `eth_call`, and decodes the results. A failed sub-call becomes
`Error.Reverted`, so the caller sees the same error shape as a direct call.

`wait_for_receipt` polls `eth_getTransactionReceipt`. `confirmations = 1`
returns as soon as the transaction is mined; a larger value waits until the
head is at least `receipt.block_number + confirmations - 1`. A retryable
transport error is retried within the same deadline. The deadline covers
poll sleeps and in-flight receipt and confirmation requests, and expiry
returns a transport `Timeout`. Eio can interrupt a cancellation-aware
transport in flight. A synchronous custom transport is checked when it
returns, so a late result also yields `Timeout`.

For `eth_sendRawTransaction`, the provider returns the hash of the submitted raw
bytes when the RPC error has a recognized duplicate code and message. It trims
surrounding whitespace and compares the whole message case-insensitively.

| RPC code | Duplicate message |
| --- | --- |
| `-32000` | `already known`, `AlreadyKnown`, or `known transaction` |
| `-32000` | `known transaction: <hash>` with the full hash of the submitted bytes, optionally prefixed by `0x` |
| `-32010` | `AlreadyKnown` |
| `1000` | `Already known transaction` |

Other RPC errors, including `unknown transaction` and reports naming a different
hash, reach the caller as errors.

## Nonce manager

`Nonce.t` keeps one `Eio.Mutex` and one next-nonce value per address. It reads
the pending nonce on first use, increments locally after a successful send, and
resynchronizes after a nonce error.

- Concurrent fibers and domains inside one process are serialized per address.
  The lock unlocks via `Fun.protect` on exception instead of using Eio's
  poisoning `use_rw` wrapper, so a raising callback cannot poison the address
  entry, and network calls inside `with_nonce` and `resync` remain cancellable
  (clearing the local cached nonce on `Eio.Cancel.Cancelled` so the next caller
  resynchronizes from the node).
- A nonce error triggers one resync and one retry of the callback with the new
  nonce.
- A builder, signer, or node failure does not consume the nonce.
- The local value is not a reservation on the node. Another process that shares
  the key can consume the same nonce. **Several processes that share one key
  need external coordination.** Use one writer process per key, or a queue or
  KMS that owns the nonce.

## Wallet

`Wallet.create` takes a provider and a caller-supplied `signer` record:

```ocaml
type signer = {
  address : Address.t;
  sign : Transaction.unsigned -> (Signature.t, Error.t) result;
}
```

The write pipeline reserves a nonce, calls the builder, validates signing
preflight rules (`Transaction.validate_for_signing`, including EIP-7702
authorization chain ids, and alignment between any explicit transaction
`chain_id` and the provider's chain id), signs the unsigned transaction, checks
the signature with `Transaction.sign_with`, encodes the EIP-2718 bytes, and
submits them with `eth_sendRawTransaction`. The result is the signed transaction
and the node's hash. The builder is called again with a new nonce after a nonce
error, so it must be cheap and free of side effects.

The core does not choose keystores, KMS, or hardware signers in M3. The signer
record is the seam that M5 fills.

## Tests

`test_provider.ml` covers chain id checks, balance decoding, block replacement,
Multicall success and failure, accepted duplicate submissions, rejected
duplicate lookalikes, receipt polling with confirmations, and receipt timeout.

The provider mocks exercise all five pinned reads across a modeled reorg,
including retained and unavailable state, and check exact request replay
through retry and fallback. They also cover the legacy `request_at` tag
overrides. The loopback HTTP tests check that a JSON-RPC rejection ends
fallback after a successful body read while a non-2xx or oversized response
can advance to the next endpoint. CI runs the installed legacy compile checks
and Geth transcript replay. [State-read conformance evidence](conformance.md)

`test_wallet.ml` covers sequential nonces, nonce-error resync, nonce advancement
after a duplicate acknowledgment, nonce reuse after a rejected submission or
signer failure, and two fibers receiving different nonces under one address
mutex. The signer is a local test key; the wallet does not own the key.
