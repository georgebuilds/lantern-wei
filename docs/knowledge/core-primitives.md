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
  its version. Ubuntu 24.04's 0.2.0 package includes the required headers and
  passes the suite, and Homebrew's 0.8.0 also works. The main CI matrix uses
  the system packages. A separate reference job builds pinned libsecp256k1
  0.8.0 with `scripts/build-libsecp256k1.sh` for reproducibility.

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
  bytes. Decoding takes optional `max_depth`, `max_size`, and `max_items`
  limits and checks them before copying a payload. `max_items` bounds the list
  overhead that a byte limit alone does not cover; its default is 65,536.

## Arithmetic and units

`U256` and `I256` share the convention that ordinary arithmetic is checked:
overflow and underflow raise `Overflow`, and division by zero raises
`Division_by_zero`. The `_wrapping` variants implement EVM modulo-`2^256`
semantics using Euclidean remainder, so negative intermediate results wrap
correctly. `U256.mul_div` keeps a full-precision intermediate product.

The fallible boundary constructors `of_z`, `of_string`, and `of_be_bytes`
return results, while arithmetic raises. This split is deliberate: untrusted
input is handled once at the boundary, and transaction and message builders
can use checked arithmetic without threading a result through every
expression. A `Result`-returning division variant is a possible future
addition, but it is not part of this release.

`of_string` caps decimal input at 78 digits, the width of a 256-bit value, and
`I256` allows one optional leading sign. Longer decimal input returns
`Out_of_range` before `Z.of_string` runs, so an attacker-sized string cannot
reach the bignum parser. The 66-character hexadecimal cap is unchanged.
Leading zeroes are accepted only within the decimal cap.

`Units.parse` accumulates digits in `Z.t` without floating point and then
range-checks the `U256`. Extra fractional digits are accepted only when they
are zero.

## Signatures

- The libsecp256k1 context is created eagerly at module initialization.
  `Lazy.force` is not safe when several domains make the first call, and a
  dedicated multi-domain test covers signing, verification, and recovery from
  several domains. Each domain owns its context through `Domain.DLS`;
  `Signature.randomize` seeds the calling domain and records the seed for
  domains created later. See [pre-M2 hardening](hardening.md).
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

The Eio provider, typed ABI bindings, TypeScript generation, signers, and the
Camavel overlay are later milestones. Transactions and messages arrived in M2;
see the [typed ABI codec](abi.md), [transactions](transactions.md), and
[messages](messages.md) notes. M1 does not expose JSON encoders for secrets and
does not promise to erase key material from the OCaml heap.
