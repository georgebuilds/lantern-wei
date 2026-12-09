---
type: "architecture"
title: "M1 Core Primitives"
description: "Representations, invariants, and dependency choices for the first wei modules."
tags: ["architecture", "primitives", "m1"]
status: "stable"
---

# M1 Core Primitives

Milestone M1 implements the pure primitives that the ABI, transaction, and
signer layers build on. Nothing in this layer performs IO.

| Module | Responsibility |
| --- | --- |
| `Wei.Hex` | Data and quantity encodings |
| `Wei.Keccak` | Keccak-256 |
| `Wei.Hash` | 32-byte values |
| `Wei.Address` | 20-byte addresses, EIP-55, CREATE, CREATE2 |
| `Wei.U256`, `Wei.I256` | Checked 256-bit integers |
| `Wei.Units` | Decimal ether, gwei, and token amounts |
| `Wei.Rlp` | Canonical RLP encoding and bounded decoding |
| `Wei.Signature` | secp256k1 signing, recovery, low-s, EIP-2098, DER |

## Dependency choices

- `digestif` supplies `KECCAK_256` with the original Keccak padding. A test
  pins the empty and `abc` vectors and checks that SHA3-256 differs.
- `zarith` supplies arbitrary-precision arithmetic. `U256.t` and `I256.t` are
  private `Z.t` values, so reads are free while construction stays range
  checked.
- `secp256k1` 0.5.0 is the only cryptographic binding. It is wrapped by the
  private `Secp256k1_internal` module, which converts the binding's Bigarray
  buffers to strings. A replacement binding would not change the public API.
  The system library must be built with the recovery, extrakeys, and
  schnorr-sig modules; `conf-secp256k1` only checks that a library exists, not
  its version. CI builds a pinned libsecp256k1 0.5.1 with those modules because
  Ubuntu 24.04 packages 0.2.0.

No dependency on `ocaml-evm`, Eio, Lwt, or Camavel is allowed. `ocaml-evm`
remains a differential-test oracle and a collaboration target.

## Encoding rules

- Data hex keeps leading zero bytes and always has an even number of digits.
- Quantity hex has no leading zeroes, and zero is `0x0`.
- Decoders reject missing prefixes, odd data lengths, invalid characters, and
  non-canonical quantities. Address parsing accepts an optional `0x` prefix,
  all-lowercase, or all-uppercase input, and validates mixed-case EIP-55
  checksums.
- RLP rejects the long form where the short form fits, lengths with leading
  zeroes, single bytes below `0x80` written with a length prefix, and trailing
  bytes. Decoding takes optional `max_depth` and `max_size` limits and checks
  them before copying a payload.

## Arithmetic and units

`U256` and `I256` share the convention that ordinary arithmetic is checked:
overflow and underflow raise `Overflow`, and division by zero raises
`Division_by_zero`. The `_wrapping` variants implement EVM modulo-`2^256`
semantics using Euclidean remainder, so negative intermediate results wrap
correctly. `U256.mul_div` keeps a full-precision intermediate product.

`Units.parse` accumulates digits in `Z.t` without floating point and then
range-checks the `U256`. Extra fractional digits are accepted only when they
are zero.

## Signatures

- Signing is deterministic RFC 6979 through libsecp256k1 and always produces a
  low-s signature.
- `Signature.t` carries the recovery parity separately from `r` and `s`.
- `normalize_low_s` replaces a high `s` with `n - s` and flips the parity.
- `verify` rejects high-s signatures as EIP-2 requires; `recover` accepts them
  so a caller can find the parity of an imported DER signature.
- EIP-2098 compaction stores the parity in the top bit of `s`; `to_compact`
  normalizes first and `of_compact` rejects a high `s`.
- DER parsing and serialization are strict and live in `Signature`. The DER
  result is `components`, without a parity, because DER does not encode one.
- Secret keys have a redacted printer and no JSON encoder.

## Test fixtures

`packages/wei/test/fixtures/rlptests` vendors the `RLPTests` valid and invalid
suites from `ethereum/tests` at commit
`c67e485ff8b5be9abc8ad15345ec21aa22e290d9`, with the upstream MIT license.
`scripts/vendor-rlp-tests.mjs` regenerates the committed OCaml fixture module
from those JSON files. Fixed vectors also cover EIP-55, CREATE, CREATE2,
Keccak, EIP-2098, and one deterministic signing vector from an independent
implementation; QCheck properties cover round-trips and arithmetic against Z.

## Out of scope

The Eio provider, typed ABI bindings, TypeScript generation, transactions, and
the Camavel overlay are later milestones. M1 does not expose JSON encoders for
secrets and does not promise to erase key material from the OCaml heap.
