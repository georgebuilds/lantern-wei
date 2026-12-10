# wei 0.1.0 release notes

Prepared for the first release of the three standalone packages:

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
63-entry public decoder fuzz harness, and a nightly `ocaml-evm` crosscheck. The
seven release gates are tracked in `docs/knowledge/release-gates.md`. At
preparation time the fuzzing total is 60 seconds, so gate 3 is still open.

The independent gate 6 review found five confirmed findings, including a
release blocker in the EIP-1271 selector and return-value handling. The release
is blocked until the security fixes merge and the reviewer re-confirms.

## Security status

**This release is unaudited.** Do not use it to protect production keys or real
funds. The independent review of the signing, RLP, ABI, and SIWE code found five
confirmed findings, so this preparation is not a release candidate. The first
release also requires 24 hours of accumulated decoder fuzzing without a
failure. See `SECURITY.md` for the threat model and reporting instructions.

## Installation

The opam submission is prepared but not sent. Once accepted:

```sh
opam install wei wei_eio wei_ppx
```

Until then, pin the repository:

```sh
opam pin add wei https://github.com/georgebuilds/lantern-wei.git#0.1.0
opam pin add wei_eio https://github.com/georgebuilds/lantern-wei.git#0.1.0
opam pin add wei_ppx https://github.com/georgebuilds/lantern-wei.git#0.1.0
```

The tag is created only after all seven gates hold.

## Known limits

- No WebSocket package split: the client is private to `wei_eio`.
- EIP-4844 is envelope only. Blobs, KZG commitments, proofs, and sidecars are
  out of scope.
- `wei` does not perform IO, read a clock, or draw entropy. Callers own keys,
  randomness, and the application boundary.
- Key erasure is best effort. Use a KMS or hardware wallet for valuable keys.
- `wei_camavel` waits for Camavel in opam.
