# lantern-wei

[![codecov](https://codecov.io/gh/georgebuilds/lantern-wei/graph/badge.svg?branch=main)](https://codecov.io/gh/georgebuilds/lantern-wei)

`wei` is a standalone Ethereum client library for OCaml backends. It is the
first package family under the `lantern` umbrella.

Website: [georgebuilds.github.io/lantern-wei](https://georgebuilds.github.io/lantern-wei/)

> **Status: 0.1.0 prepared, release blocked.** M1 through M6 and M3b are
> complete. The `wei` package implements
> Keccak-256, hex, hashes, EIP-55 addresses, U256 and I256, units, RLP,
> secp256k1 signatures, a typed ABI codec, contract ABI JSON, transaction
> envelopes through EIP-7702, EIP-191 and EIP-712 message hashing, EIP-4361
> SIWE messages, typed JSON-RPC requests with pure codecs, Multicall3, the
> payload-based signer interface with a local key signer, Ethereum keystore v3
> in the `wei.keystore` sublibrary, the DER and parity helpers for KMS
> adapters, and the subscription request and notification codecs. `wei_eio`
> provides the Eio HTTP transport with retry, fallback, and system TLS, the
> provider, the nonce manager, the write pipeline behind a caller-provided
> signer, polling block and log watchers with reorg detection, and optional
> reconnecting WebSocket subscriptions that backfill through the polling path.
> `wei_ppx` provides the `wei-bindgen` generator for typed OCaml bindings and
> viem-ready TypeScript, with an optional `%wei.contract` ppx. The optional
> Camavel overlay has contract codecs, configuration, Sign-In with Ethereum,
> and a reorg-aware event indexer. M7 adds the conformance and fuzzing suites,
> the documentation and example application, and release preparation. The
> library is unaudited and unpublished. The historical security fixes and the
> independently reviewed raw submission acknowledgement fix have merged.
> Exact-candidate confirmation for gate 6 is pending. Public-release fuzzing
> has resumed, with 18,060 historical CPU-seconds verified on the older
> 63-entry registry at resumption. Gate 3 remains open.
> [Release gate ledger](docs/knowledge/release-gates.md)

## Packages

| Package | Location | Purpose | Boundary |
| --- | --- | --- | --- |
| `wei` | [`packages/wei`](packages/wei) | Primitives, ABI, transactions, RPC codecs, and signing | Pure: it does not perform IO or depend on Eio |
| `wei_eio` | [`packages/wei_eio`](packages/wei_eio) | HTTP transports, provider, nonce manager, and watchers | Eio only: it does not depend on Lwt |
| `wei_ppx` | [`packages/wei_ppx`](packages/wei_ppx) | `wei-bindgen`, the TypeScript emitter, and the optional `%wei.contract` ppx | Build time: it does not perform network IO |
| `wei_camavel` | [`overlays/wei_camavel`](overlays/wei_camavel) | Optional [Camavel](https://github.com/georgebuilds/camavel) integration | The only package that may depend on Camavel |

Dependencies point in one direction: `wei_camavel` uses `wei_eio`, and both
`wei_eio` and `wei_ppx` use `wei`. CI enforces these boundaries.

The standalone packages target OCaml 5.2 and later. The overlay targets OCaml
5.5 and later, because Camavel does.

## Implemented modules

The `wei` package currently exports:

- `Wei.Hex`: canonical data and quantity encodings.
- `Wei.Keccak`: Keccak-256 with the original padding.
- `Wei.Hash`: 32-byte values.
- `Wei.Address`: EIP-55 checksums, CREATE, and CREATE2 derivation.
- `Wei.U256`, `Wei.I256`: checked 256-bit arithmetic with wrapping variants.
- `Wei.Units`: exact decimal parsing and formatting for ether, gwei, and tokens.
- `Wei.Rlp`: canonical RLP, with bounded decoding.
- `Wei.Signature`: deterministic low-s signing, verification, recovery,
  EIP-2098 compaction, and DER import and export.
- `Wei.Signer`: a payload-based signing interface over transactions, EIP-191
  messages, EIP-712 typed data, and EIP-7702 authorizations, with the canonical
  digest for each payload.
- `Wei.Local_signer`: a deterministic local secp256k1 signer. The key is held
  in a Bigarray and overwritten by `dispose`; erasure remains best effort.
- `Wei_keystore.Keystore`: Ethereum keystore v3 JSON with scrypt and PBKDF2,
  AES-128-CTR, a constant-time MAC check, bounded parsing, and decryption to a
  `Local_signer`.
- `Wei.Kms`: DER-encoded ECDSA signature parsing, low-s normalization,
  recovery-parity discovery by trial recovery, and a `Signer.t` adapter for a
  caller-supplied DER-producing signer. It does not include a network client.
- `Wei.Abi`: typed ABI witnesses, strict head/tail encoding and decoding,
  canonical type strings, selectors, event topics, and revert classification.
- `Wei.Abi_json`: bounded contract ABI JSON parsing, canonical signatures, and
  selectors for functions, events, and custom errors.
- `Wei.Transaction`: legacy, EIP-155, EIP-2930, EIP-1559, EIP-4844 envelope,
  and EIP-7702 transactions, with strict decoding and signing via
  `Wei.Signature`.
- `Wei.Message`: EIP-191 personal message hashing, signing, and recovery.
- `Wei.Typed_data`: EIP-712 typed-data hashing over ABI record descriptors and
  a bounded dynamic `eth_signTypedData_v4` parser.
- `Wei.Siwe`: strict EIP-4361 formatting, parsing, hashing, signing, and
  signature verification.
- `Wei.Block`, `Wei.Log`, and `Wei.Receipt`: pure block, log, and receipt
  values with strict JSON decoding.
- `Wei.Rpc`: a typed JSON-RPC request GADT and pure encoders and decoders for
  chain, state, fee, call, transaction, receipt, log, block, and subscription
  methods. `Wei.Rpc.Call`, `Wei.Rpc.Transaction`, and `Wei.Rpc.Fee_history`
  model the method-specific payloads.
- `Wei.Subscription`: `newHeads` and `logs` subscription parameters and the
  `eth_subscription` notification decoder, including the node's `removed` flag
  for a log.
- `Wei.Rpc.state_read` and `Wei_eio.Provider.request_state` support EIP-1898
  block selectors for call, balance, nonce, code and storage reads.
- `Wei.Error`: transport, JSON-RPC, revert, decode, encode, and signer errors,
  with endpoint labels that never carry a URL.
- `Wei.Call` and `Wei.Contract`: typed contract calls with a mutability index,
  and the target-address handle used by generated bindings.
- `Wei.Event`: topic checks, indexed value and hash decoding, non-indexed data
  decoding with `Abi.decode_tuple`, and event filter construction.
- `Wei.Multicall`: an applicative Multicall3 encoder and decoder with
  `aggregate3`, `aggregate3Value`, per-call outcomes, and revert
  classification.
- `Wei_eio.Transport`: cohttp-eio HTTP, tls-eio with system certificates,
  transport-only fallback, retry with jitter and `Retry-After`, and `of_fun`
  mocks.
- `Wei_eio.Provider`: chain id checks, typed requests, block-tag reads,
  typed `Provider.read` calls, Multicall3, receipt polling, and the
  `Provider.write` helpers that delegate to `Wallet`.
- `Wei_eio.Nonce` and `Wei_eio.Wallet`: per-address nonce management and a
  write pipeline with a caller-provided signer. `Wallet.write` takes a typed
  nonpayable or payable call; `Wallet.write_payable` requires a value;
  `Wallet.write_builder` is the low-level escape hatch.
- `Wei_eio.Watch`: polling block and log watchers with parent-hash reorg
  detection and `Log.Added` and `Log.Removed` events, plus optional WebSocket
  subscriptions. A subscription notification wakes the poller; a reconnect
  backfills from the last seen block and deduplicates the overlap. Polling
  remains the source of truth.
- `Wei_eio.Siwe`: EIP-4361 challenge verification with domain, URI, chain,
  nonce, and time-window checks, key recovery, and an injected EIP-1271
  fallback.
- `Wei_eio.Eip1271`: a provider-backed `isValidSignature(bytes32,bytes)` call
  that sends the raw four-byte selector, accepts only the 32-byte magic value
  followed by 28 zero bytes, and treats a revert as false.
- `Wei_eio.Reorg`: canonical cursor check plus an orphaned parent walk that
  returns the reverted blocks newest first and the last common block.
- `wei-bindgen`: the `ocaml` subcommand generates typed calls, event modules,
  and `decode_error`; the `typescript` subcommand emits a viem-ready `const`
  ABI with an optional address map and a stale-output `--check` mode.
- `%wei.contract "abi/erc20.json"`: the optional ppx from the `wei_ppx.ppx`
  sublibrary, with `(preprocessor_deps)` for rebuilds.
- `Wei_camavel.Contracts`: `Contract.custom` codecs for addresses, hashes, and
  uint256 values, with Camavel round-trip fixtures.
- `Wei_camavel.Config`: `WEI_RPC_URLS`, `WEI_CHAIN_ID`, `WEI_SIWE_DOMAIN`, and
  keystore-file signer configuration, with a startup chain-id check and
  redacted endpoint printers.
- `Wei_camavel.Siwe`: `POST /siwe/nonce` and `POST /siwe/verify` with an
  atomically claimed server-side nonce, Camavel CSRF and rate limits, EIP-4361
  field and time checks, EIP-1271 contract wallets, linked-wallet login, and
  session regeneration.
- `Wei_camavel.Indexer`: a per-contract cursor, PostgreSQL and SQLite
  migrations, a `Without_overlapping` cron task, bounded durable jobs,
  exactly-once application in one transaction, finalized indexing by default,
  and an `on_revert` reorganization walk.

Design notes are in [`docs/knowledge`](docs/knowledge/index.md). The RLP,
ABI, and transaction conformance fixtures are pinned subsets of
`ethereum/tests` with their licenses, and the skip policy is documented in
[`packages/wei/test/fixtures/CONFORMANCE.md`](packages/wei/test/fixtures/CONFORMANCE.md).
The binding corpus uses pinned OpenZeppelin and Uniswap artifacts with their
licenses, listed in `packages/wei_ppx/test/abi/README.md`.

## Examples

[`overlays/wei_camavel/example`](overlays/wei_camavel/example/README.md) is a
small read-only Camavel page that shows an ERC-20 balance. Camavel serves the
HTML, and `wei_eio.Provider.read` performs the typed `balanceOf(address)` call.
It is the application required by the release path. The overlay CI job builds
it with `@all`.

## Conformance and cross-library checks

The pinned `ethereum/tests` fixtures are checked on every push. The explicit
skip list records each skipped fixture and its reason. The Anvil job runs a
local node and covers transaction types 0, 1, 2, and 4 and the five EIP-1898
reads at canonical blocks. CI also checks installed legacy RPC compatibility
and replays the recorded Geth retained-orphan responses offline. A nightly
workflow runs `reuna-labs/ocaml-evm` in a dedicated opam switch and compares the
hex, address, U256, hash, Keccak, and ABI layers.

The public decoders share one mutational fuzz harness with 65 entries. A
one-second slice runs in the ordinary test suite, and a nightly workflow runs a
one-hour budget. Release gate 3 requires 24 accumulated hours without a
failure. Credited time and decoder coverage are verified from successful run
artifacts.

## Security and fuzzing

The library is **unaudited**. Use local test fixtures and test keys for
evaluation. See the threat model, limits of key erasure, and reporting
instructions in [SECURITY.md](SECURITY.md).

Each domain owns its libsecp256k1 signing context. `Signature.randomize` seeds
the calling domain and records the seed for domains created later; call it once
at startup before spawning signer domains. `Local_signer` holds its key in a
Bigarray and overwrites it on `dispose`, but the OCaml runtime and
libsecp256k1 can copy key bytes during a call, so erasure is best effort.

QCheck properties print their seed and accept `WEI_QCHECK_SEED` to replay a
failure. The nightly workflow fuzzes every public decoder with a fixed CPU-time
budget; `WEI_FUZZ_SEED` and `WEI_FUZZ_SECONDS` reproduce a local run:

```sh
WEI_FUZZ_SEED=42 WEI_FUZZ_SECONDS=60 dune exec packages/wei/test/fuzz/fuzz_decoders.exe
```

The normal test suite runs a one-second smoke slice of the same harness. The
nightly budget is one hour, and the workflow accumulates successful time across
runs for release gate 3.

## Dependencies

`wei` uses `digestif` for Keccak, `zarith` for arithmetic, `yojson` for ABI
JSON, EIP-712 JSON, and keystore JSON, and the
[`secp256k1`](https://github.com/dakk/secp256k1-ml) opam binding for signatures.
The `wei.keystore` sublibrary also uses `mirage-crypto` for AES-128-CTR,
`kdf` for scrypt and PBKDF2, and `eqaf` for the constant-time MAC comparison.
`wei_eio` uses `base64` and `digestif` for the WebSocket handshake and
`mirage-crypto-rng` for the WebSocket masks and TLS.
The binding needs a system `libsecp256k1` built with the recovery, extrakeys,
and schnorr-sig modules. Ubuntu 24.04's `libsecp256k1-dev` 0.2.0 includes those
headers and works, as does Homebrew's current release. `conf-secp256k1` does
not check the library version, so a distribution that strips those modules
will fail at compile or link time.

The main CI matrix uses the system packages. A separate reference job builds a
pinned libsecp256k1 0.8.0 with
[`scripts/build-libsecp256k1.sh`](scripts/build-libsecp256k1.sh). To use the
same build locally:

```sh
./scripts/build-libsecp256k1.sh "$HOME/.local/opt/secp256k1"
export PKG_CONFIG_PATH="$HOME/.local/opt/secp256k1/lib/pkgconfig:$PKG_CONFIG_PATH"
```

`ocaml-evm` is a differential-test oracle and a collaboration target, not a
dependency.

## Development

You need opam, OCaml 5.2 or later, and Dune 3.17 or later.

```sh
dune build --profile ci @all @install @melange @check @fmt
dune runtest
dune build @doc
./scripts/check-package-boundaries.sh
opam lint ./*.opam overlays/wei_camavel/*.opam
knp --root docs/knowledge validate --strict --check-links-from AGENTS.md
```

The Anvil differential suite runs when `anvil` is on `PATH` or `ANVIL_BIN` is
set. Without either, it prints a skip notice and exits successfully. The suite
also exercises generated bindings end to end, so it needs the corpus build:

```sh
PATH="$HOME/.foundry/bin:$PATH" dune exec packages/wei_eio/test/test_anvil.exe
```

Release preparation is documented in [`RELEASE.md`](RELEASE.md), with the
user-facing notes in [`RELEASE_NOTES.md`](RELEASE_NOTES.md). The tag, GitHub
release, and opam submission require all seven gates and separate authorization.

The TypeScript check needs Node and the pinned viem dependency:

```sh
npm ci --prefix packages/wei_ppx/test/typescript
npm run check --prefix packages/wei_ppx/test/typescript
```

`./scripts/check-opam-closure.sh` is meaningful in a switch that contains only
`wei` and its dependencies. CI runs it in a fresh switch.

The overlay is a separate Dune project. Build the standalone packages first,
then build Camavel from its checkout and run the overlay check against both
install trees. Camavel is not in opam yet, so the script uses `OCAMLPATH`
rather than changing the switch:

```sh
dune build @install
(cd "$CAMAVEL_ROOT" && dune build @install)
CAMAVEL_ROOT="$CAMAVEL_ROOT" ./scripts/check-overlay.sh
```

CI pins Camavel at commit `65a58d7b90b96c7f2791a5d08667b85ac281cc79` in a
dedicated overlay job. The overlay is not published to opam until Camavel is.

## License

MIT. See [LICENSE](LICENSE).
