# Changelog

## Unreleased

- Implemented the M1 core primitives in `wei`:
  - Keccak-256, hexadecimal data and quantity encodings, and 32-byte hashes.
  - EIP-55 addresses, including CREATE and CREATE2 derivation.
  - Range-checked U256 and I256 arithmetic with wrapping variants.
  - Exact decimal parsing and formatting for ether, gwei, and tokens.
  - Canonical RLP encoding and bounded decoding, tested against a pinned
    `ethereum/tests` `RLPTests` subset.
  - secp256k1 signing, verification, recovery, EIP-2 low-s normalization,
    EIP-2098 compaction, and strict DER import and export.
- Added `digestif`, `zarith`, and `secp256k1` dependencies, plus Alcotest and
  QCheck for tests.
- Added CI steps that check formatting and build the documentation.
- Added the [M1 core primitives](docs/knowledge/core-primitives.md) design note.

### Fixed after review

- Create the secp256k1 context eagerly so concurrent first calls from several
  domains cannot raise `CamlinternalLazy.Undefined`, with a dedicated
  multi-domain test.
- Parse hex quantities with `Z.of_string_base` instead of rebuilding a bignum
  per digit, and reject oversized hex input in `U256.of_string`.
- Use the system libsecp256k1 in the main CI matrix. The pinned source build is
  now a separate reference job at version 0.8.0.
- Associate the test suite with the `wei` package and declare its test
  dependencies, so `opam install wei --with-test` works.
- Make `U256.of_string` and `I256.of_string` agree on `0x`/`0X`, leading
  zeroes, and negative hex, and document the compressed public key form.
- Add RLP `max_items`, reject `max_size = 0` single bytes, and add the missing
  EIP-1014, CREATE nonce, scalar bound, and full-width arithmetic tests.
- Add the clean-switch closure and oldest-allowed-dependency CI jobs.

### Pre-M2 hardening

- Raise the default RLP `max_items` from 4,096 to 65,536 and pin the default
  with a test.
- Print the QCheck seed, accept `WEI_QCHECK_SEED`, add printers, generate
  full-width and boundary values, and cover `div`, `rem`, and `mul_div`.
- Add `Signature.randomize`, which builds a fresh randomized context from a
  caller seed; extend the multi-domain test to randomize while other domains
  sign.
- Install `./wei.opam` in the clean-switch closure job so it survives the M3
  Eio package.
- Add `SECURITY.md` with the threat model, the unaudited status, and the limits
  of key erasure.
- Add a nightly decoder fuzzing workflow with a fixed time budget and a
  reproducible seed.
- Add typed ABI witnesses and codec in `Wei.Abi`, with strict canonical
  decoding, limits, selectors, event topics, revert classification, and the
  `ethereum/tests` ABITests vectors.
- Add `Wei.Abi_json` with bounded parsing of every ABI entry kind,
  canonicalization of aliases, tuples, and arrays, and independent contract
  fixtures.
- Add `Wei.Transaction`: legacy and EIP-155, EIP-2930, EIP-1559, EIP-4844
  envelope, and EIP-7702 envelopes; low-s enforcement on decode; strict
  canonical decoding; signing hashes; sender recovery; EIP-7702 authorization
  helpers; and a pinned `ethereum/tests` `TransactionTests` subset.
- Add the 65-byte `r || s || v` signature format with an explicit policy for
  `v` values 0/1 and 27/28.
- Add `Wei.Message` for EIP-191 personal signing and recovery.
- Add `Wei.Typed_data` for EIP-712 hashing, with a typed API over ABI record
  descriptors and a bounded dynamic `eth_signTypedData_v4` parser.
- Add `Wei.Siwe` for strict EIP-4361 message formatting, parsing, hashing,
  signing, and signature verification.
- Apply the OCaml 5.5 idiom bar: result-based encoding, parsing, and decoding
  in the ABI, ABI JSON, EIP-712, and transaction layers; `Abi.encode_call`,
  `Abi.encode_args`, `Typed_data.hash`, and `Typed_data.hash_struct` now return
  results; argument slots use `Dynarray`; and `equal` and `Format` printers
  were added for the public value types.
- Give every domain its own libsecp256k1 signing context through `Domain.DLS`.
  Concurrent signing in several domains no longer shares one context.
  `Signature.randomize` now seeds the calling domain's context and records the
  seed for domains created later; existing domains keep their own contexts.
