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
