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
- Added CI steps that build a pinned libsecp256k1 with the modules the binding
  needs, check formatting, and build the documentation.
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
