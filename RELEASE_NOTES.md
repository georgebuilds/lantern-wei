# wei 0.1.0 release notes

Draft for the first release of the three standalone packages:

- `wei` 0.1.0: pure Ethereum core for OCaml.
- `wei_eio` 0.1.0: Eio transport, provider, wallet, and watchers.
- `wei_ppx` 0.1.0: typed binding and TypeScript generation.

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
- `wei_eio` HTTP and TLS transports with retry and fallback, a chain-checked
  provider, a per-address nonce manager and wallet, polling watchers with reorg
  detection, and reconnecting WebSocket subscriptions that backfill through
  polling.
- A local signer, keystore v3, a payload-based signer interface, and DER and
  parity helpers for a caller-supplied KMS adapter.

## Testing evidence

The release path includes pinned `ethereum/tests` subsets with an explicit
skip list, an Anvil differential suite for transaction types 0, 1, 2, and 4, a
65-entry public decoder fuzz harness, and a nightly `ocaml-evm` crosscheck.
Public-release fuzzing resumed with 18,060 verified historical CPU-seconds
on the 63-entry registry and zero credited campaign seconds on the expanded
registry at resumption. Gate 3 remains open pending the full 24 hours of
verified fuzzing. [Release gate ledger](docs/knowledge/release-gates.md)

The historical gate 6 findings were fixed and re-reviewed. The subsequent
qualified candidate review found a raw submission acknowledgement issue.
PR #43 fixed it and merged after two independent reviews of the change.
Coordinator confirmation for the exact release candidate remains pending.

## Security status

**The library is unaudited and unpublished.** Do not use it to protect
production keys or real funds. See the threat model and reporting instructions
in [`SECURITY.md`](SECURITY.md).

## Installation

After the packages are accepted into opam:

```sh
opam install wei wei_eio wei_ppx
```

Once the authorized release tag exists, the repository can also be pinned:

```sh
opam pin add wei https://github.com/georgebuilds/lantern-wei.git#0.1.0
opam pin add wei_eio https://github.com/georgebuilds/lantern-wei.git#0.1.0
opam pin add wei_ppx https://github.com/georgebuilds/lantern-wei.git#0.1.0
```

The tag and publication require all seven gates to hold and separate
authorization.

## Known limits

- No WebSocket package split: the client is private to `wei_eio`.
- EIP-4844 is envelope only. Blobs, KZG commitments, proofs, and sidecars are
  out of scope.
- `wei` does not perform IO, read a clock, or draw entropy. Callers own keys,
  randomness, and the application boundary.
- Key erasure is best effort. Use a KMS or hardware wallet for valuable keys.
- `wei_camavel` waits for Camavel in opam.
