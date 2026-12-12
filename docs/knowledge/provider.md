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
Provider.read : t -> ?block:Block.tag -> ([< `View | `Pure ], 'a) Call.t -> ('a, Error.t) result
Provider.multicall : t -> ?block:Block.tag -> 'a Multicall.t -> ('a, Error.t) result
Provider.wait_for_receipt : t -> clock:_ Eio.Time.clock -> ... -> Hash.t -> (Receipt.t, Error.t) result
```

`create` sends `eth_chainId` to every underlying endpoint and requires one
chain id. `Transport.endpoints` sees through a retry wrapper and flattens a
fallback, so a provider cannot start against a mixed set of endpoints. A
mismatch is `Error.Decode`, and a failed endpoint fails startup. The provider
keeps one transport and an atomic request id counter.

`read` is `request` with the block tag replaced on the requests that have one.
It affects `eth_getBalance`, `eth_getTransactionCount`, `eth_call`, and
`eth_estimateGas`. Other requests are unchanged.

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

`eth_sendRawTransaction` has one special case: if the node answers with
"already known" or "known transaction", the provider returns the hash computed
from the raw bytes instead of an error. The bytes and the hash are fixed, so a
resend after a timeout is safe.

## Nonce manager

`Nonce.t` keeps one `Eio.Mutex` and one next-nonce value per address. It reads
the pending nonce on first use, increments locally after a successful send, and
resynchronizes after a nonce error.

- Concurrent fibers and domains inside one process are serialized per address.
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

The write pipeline reserves a nonce, calls the builder, signs the unsigned
transaction, checks the signature with `Transaction.sign_with`, encodes the
EIP-2718 bytes, and submits them with `eth_sendRawTransaction`. The result is
the signed transaction and the node's hash. The builder is called again with a
new nonce after a nonce error, so it must be cheap and free of side effects.

The core does not choose keystores, KMS, or hardware signers in M3. The signer
record is the seam that M5 fills.

## Tests

`test_provider.ml` covers chain id checks, balance decoding, block replacement,
Multicall success and failure, already-known submission, receipt polling with
confirmations, and receipt timeout.

`test_wallet.ml` covers sequential nonces, nonce-error resync, already-known
submission, signer failure without nonce consumption, and two fibers receiving
different nonces under one address mutex. The signer is a local test key; the
wallet does not own the key.
