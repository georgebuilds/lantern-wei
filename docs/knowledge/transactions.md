---
type: "architecture"
title: "Transactions and Signatures"
description: "Envelope types, signing hashes, validation, and the 65-byte signature format."
tags: ["architecture", "transactions", "m2"]
status: "stable"
---

# Transactions and Signatures

`Wei.Transaction` implements the pure transaction envelope layer. It does not
talk to a node, manage nonces, or produce blob sidecars. Keystore and KMS
signers are M5; this module only attaches a `Wei.Signature.t` produced by the
M1 signing code.

## Envelopes

| Type | Chain id | Fee fields | Destination | Extra |
| --- | --- | --- | --- | --- |
| legacy | optional, EIP-155 | `gas_price` | optional | |
| EIP-2930 | required | `gas_price` | optional | access list |
| EIP-1559 | required | priority and max fee | optional | access list |
| EIP-4844 | required | priority, max fee, blob fee | required | versioned hashes |
| EIP-7702 | required | priority and max fee | required | authorizations |

Unsigned and signed values are different types. `signed` is abstract: the only
constructors are `sign_with` and `decode`, and both reject a high `s`. A signed
value therefore always carries a recoverable low-s signature. `sign_with`
validates signing preflight rules with `validate_for_signing`, while `decode`
validates consensus envelope rules with `validate`.

## Signing hashes

- Legacy pre-EIP-155 hashes `rlp([nonce, gas_price, gas, to, value, data])`.
- Legacy EIP-155 appends `[chain_id, 0, 0]` to that payload.
- Typed transactions hash the type byte followed by the unsigned payload, as
  EIP-2718 specifies.
- An EIP-7702 authorization hashes `0x05 || rlp([chain_id, address, nonce])`.

`decode` does not recover the sender. Recovery is a separate EC operation in
`sender`, because some callers only need to forward raw bytes.

## Validation

The following are rejected while decoding or during `validate`:

- nonces at or above `2^64 - 1`, because EIP-2681 caps an account nonce and a
  transaction at the cap could not be executed; gas limits at or above `2^64`;
- a zero chain id, and a legacy EIP-155 chain id above `2^255 - 19` (so
  `2 * chain_id + 36` always fits in a 256-bit `v`);
- a max priority fee above the max fee;
- a type-3 transaction without a destination, without blob versioned hashes, or
  with a hash whose first byte is not the KZG version `0x01`;
- a type-4 transaction without a destination or with an empty authorization
  list, an authorization nonce at or above `2^64 - 1`, or a high-s
  authorization signature;
- non-canonical RLP integers, leading zeroes, values wider than 256 bits,
  addresses that are neither empty nor 20 bytes, access-list storage keys that
  are not 32 bytes, and wrong field counts.

The decoder does not enforce execution rules that need state, such as intrinsic
gas, the gas-limit times price product, account balance, or whether a chain id
matches the node's network. Under EIP-7702, an authorization tuple whose
`chain_id` is neither zero nor the executing chain id is skipped during
execution without invalidating the envelope, so `decode`, `validate`,
`signing_hash`, and `sender` preserve valid type-4 envelopes that contain one.
Signing preflight in `validate_for_signing` and `sign_with` requires every
authorization's `chain_id` to be zero or equal to `transaction.chain_id`,
returning `Authorization_chain_id_mismatch` otherwise. The conformance test
skips execution-layer cases with a reason instead of pretending that decoding
proves them.

## EIP-4844 is envelope-only

A type-3 value carries `blob_versioned_hashes` but no blobs, KZG commitments,
KZG proofs, or network wrapper. That is deliberate: opam has no maintained KZG
binding, and backend applications rarely post blobs. A node rejects a type-3
submission without its sidecar, so a wallet must add the sidecar elsewhere or
use a node that builds it. The type and documentation state this limit instead
of hiding it.

## The 65-byte signature format

`Signature.of_bytes` and `Signature.to_bytes` implement `r || s || v`:

- `v` is `0` or `1`, the parity used by typed data and some wallets, or `27`
  or `28`, the legacy convention. Every other value, including EIP-155's
  chain-encoded values, is rejected.
- A high `s` is accepted when parsing, because old wallets produced high-s
  message signatures and EIP-2 applies to transactions. `to_bytes` normalizes
  low-s first and flips the parity, so output is canonical.

## Fixtures

`packages/wei/test/fixtures/transactiontests` is a pinned subset of
`ethereum/tests` `TransactionTests` at commit
`c67e485ff8b5be9abc8ad15345ec21aa22e290d9`, with the upstream MIT license. It
contributes 47 valid and 157 invalid cases across legacy, EIP-2930, and
EIP-1559. Seven invalid cases depend on intrinsic gas or the gas-limit times
price product and are skipped with a reason; twenty-one `INVALID_CHAINID`
cases decode correctly but belong to another network, so the test requires
their chain id to be nonzero rather than expecting the decoder to know the
test network. Two cases fail only at EC recovery and are rejected by `sender`.

`packages/wei/test/transaction_vectors.ml` holds independent vectors generated
with ethers 6.17.0 for every envelope, including EIP-4844 and EIP-7702, with
the transaction hash, signing hash, sender, access list, blob hashes, and
authorization signatures.

## Out of scope

- Blob sidecars, KZG commitments, and proofs.
- Nonce management, gas estimation, and fee suggestions.
- Keystore v3 and KMS signers.
- Anvil and node differential tests, which are M3.
