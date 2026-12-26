# wei 0.1.0 release notes

This first release covers the three standalone packages. `wei` provides the
pure Ethereum core. `wei_eio` provides Eio transport, provider, wallet, and
watchers. `wei_ppx` generates typed OCaml bindings and TypeScript.

`wei_camavel` is not part of this release. It targets OCaml 5.5 and depends on
Camavel, which is not in opam yet. It stays in the repository with its own
version and build.

## Highlights

- Keccak-256, canonical hex quantities, EIP-55 addresses, checked U256 and
  I256 arithmetic, exact decimal units, and bounded canonical RLP.
- Deterministic low-s secp256k1 signing, verification, recovery, EIP-2098
  compaction, strict DER import, EIP-191 messages, EIP-712 typed data, and
  EIP-4361 SIWE.
- Typed ABI witnesses and a strict codec, bounded ABI JSON, legacy and typed
  transaction envelopes through EIP-7702, and EIP-4844 envelope handling.
- A typed JSON-RPC request GADT with pure codecs, Multicall3, a `wei-bindgen`
  generator for typed OCaml bindings, a viem-ready TypeScript emitter, and an
  optional ppx.
- Typed EIP-1898 block selectors for calls and balance, nonce, code, and
  storage reads. Existing typed RPC requests and provider methods keep
  their interfaces.
- `wei_eio` HTTP and TLS transports with retry and fallback, a chain-checked
  provider, a per-address nonce manager and wallet, polling watchers with reorg
  detection, and reconnecting WebSocket subscriptions that backfill through
  polling.
- A local signer, keystore v3, a payload-based signer interface, and DER and
  parity helpers for a caller-supplied KMS adapter.

## Testing evidence

The release path includes pinned `ethereum/tests` fixtures, Anvil
differentials for transaction types 0, 1, 2, and 4 and the five EIP-1898
reads at canonical blocks, installed-package compatibility checks, an
offline retained-orphan Geth replay, and a nightly `ocaml-evm` crosscheck.

The verified 2026-12-19 fuzz snapshot records 90,060 aggregate CPU-seconds
across successful runs on several commits, including 72,000 seconds on the
65-entry registry. The campaign passed the approved aggregate release
threshold with historical time carried forward. The engineering base
`5231d303` passed independent source review. The next two merges changed
only landing files. [Release gate ledger](https://github.com/georgebuilds/lantern-wei/blob/0.1.0/docs/knowledge/release-gates.md)

## Security status

**The library is unaudited.** Do not use it to protect production keys or
real funds. See the threat model and reporting instructions
in [`SECURITY.md`](https://github.com/georgebuilds/lantern-wei/security/policy).

## Installation

Check GitHub Releases for the `0.1.0` source archive. Opam registry
submission is on hold. Once the tag is available on GitHub, install from it
with opam pins. [GitHub Releases](https://github.com/georgebuilds/lantern-wei/releases)

```sh
opam pin add wei https://github.com/georgebuilds/lantern-wei.git#0.1.0
opam pin add wei_eio https://github.com/georgebuilds/lantern-wei.git#0.1.0
opam pin add wei_ppx https://github.com/georgebuilds/lantern-wei.git#0.1.0
```

## Known limits

- No WebSocket package split: the client is private to `wei_eio`.
- EIP-4844 is envelope only. Blobs, KZG commitments, proofs, and sidecars are
  out of scope.
- `wei` does not perform IO, read a clock, or draw entropy. Callers own keys,
  randomness, and the application boundary.
- Key erasure is best effort. Use a KMS or hardware wallet for valuable keys.
- `wei_camavel` waits for Camavel in opam.
