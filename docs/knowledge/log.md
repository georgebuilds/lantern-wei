# Activity Log

## 2026-12-31

- Moved the [Camavel overlay](camavel-overlay.md) test pin to Camavel 0.3.2 and
  set its Camavel range to `>= 0.2.0` and `< 0.4.0`. The previous lower bound,
  0.1.1, did not build.

## 2026-12-26

- Integrated [coverage reporting](package-boundaries.md) with the full CI
  matrix and the prose-only validation path. The Codecov upload takes the
  Cobertura report from the Ubuntu OCaml 5.5 test run.

## 2026-12-15

- Wired optional `bisect_ppx_ng` Dune instrumentation across the testable
  libraries while preserving the [package boundaries](package-boundaries.md),
  added an informational `codecov.yml` and the README coverage badge, and
  updated the Ubuntu OCaml 5.5 CI job to generate Cobertura `coverage.xml` and
  upload it to Codecov.

## 2026-12-14

- Completed Round 2 quality-pass hardening across [ABI](abi.md),
  [WebSocket subscriptions](websocket.md), [watchers](watchers.md),
  [SIWE](siwe.md), [bindings](bindings.md), and the
  [Camavel overlay](camavel-overlay.md) (12 verified findings: bounded public
  SIWE JSON nesting, WebSocket cancel socket cleanup and cumulative handshake
  header cap, `Watch.websocket` `timeout_s` validation and `eth_subscribe`
  timeout, optional `0x`/`0X` signature prefixes in `Wei_eio.Siwe.verify`,
  `Watch.blocks` start-block clamping, `Reorg.find_common` bounds and header
  verification, negative `Fixed_array` witness validation, `Wei_camavel.Siwe`
  RNG preservation and whitespace rejection, `wei-bindgen` chain ID and module
  name/witness validation, and `Indexer.valid_name` leading character checks).
- Remediated 19 verified quality-pass findings across [ABI](abi.md),
  [transactions](transactions.md), [SIWE](siwe.md),
  [WebSocket subscriptions](websocket.md), [watchers](watchers.md),
  [provider, nonce manager, and wallet](provider.md),
  [Eio transports](transport.md), [bindings](bindings.md), and the
  [Camavel overlay](camavel-overlay.md).

## 2026-12-13

- Remediated nine verified quality-pass findings across
  [watchers](watchers.md), [transactions](transactions.md),
  [signers](signers.md), [bindings](bindings.md), [SIWE](siwe.md),
  [provider, nonce manager, and wallet](provider.md),
  [Eio transports](transport.md), [WebSocket subscriptions](websocket.md), and
  the [Camavel overlay](camavel-overlay.md).
- Added [typed EIP-1898 state reads](rpc.md) and recorded
  [canonical-history and retained-orphan conformance evidence](conformance.md).

## 2026-12-09

- Fixed the gate 6 release blocker in [EIP-1271](camavel-overlay.md): the call
  now sends the raw four-byte selector and accepts only the 32-byte magic value
  with zero padding, with literal calldata, echoed-input, non-zero-padding,
  short-return, and Anvil wallet tests.
- Bounded [EIP-712](messages.md) encoding: type hashes are cached once per
  document, custom types and fields resolve through indices, and the type
  graph is validated in one pass. Array dimensions are capped and reversed
  once at parse time.
- Hardened the [keystore](signers.md) scrypt check with a separate `128 * r * p`
  working-memory limit, and corrected the security claims in `SECURITY.md`, the
  README, and the knowledge bundle.
- Recorded the independent gate 6 review failure: five confirmed findings,
  including a release blocker in EIP-1271 selector and return-value handling.
  The release stays blocked until the security-fix workstream merges and the
  reviewer re-confirms. No tag, GitHub release, or opam submission was created.
- Prepared the `0.1.0` release: the shared version is `0.1.0` in `dune-project`,
  `wei`, `wei_eio`, and `wei_ppx` release together, `CHANGELOG.md` has the 0.1.0
  section, `RELEASE_NOTES.md` has the user-facing notes, and `RELEASE.md`
  records the annotated-tag, dune-release, GitHub, and opam commands. No tag,
  release, or submission was created; the seven gates are still pending.
- Added the documentation and release-preparation work: every public value in
  the four packages now has an `odoc` comment, the read-only
  [token balance example](example-app.md) builds with the overlay, and the
  `SECURITY.md` threat model and unaudited notice were reviewed for the release.
- Added the M7 conformance and fuzzing work: [conformance fixtures](conformance.md)
  with an explicit skip list, Anvil differential cases for transaction types 0,
  1, 2, and 4, a 63-entry [decoder fuzz harness](fuzzing.md) with a bounded
  normal-suite smoke run, a nightly one-hour accumulation workflow, the
  [ocaml-evm crosscheck](crosscheck.md) in an isolated switch, and the first
  [release gate](release-gates.md) status table. Gate 3 remains unmet until 24
  fuzzing hours accumulate.
- Added the private [WebSocket client](websocket.md): an RFC 6455 client in
  `wei_eio` with a masked frame codec, fragmentation, ping and pong, close with
  a reason, size limits, and the opening handshake. Client masks come from
  `Mirage_crypto_rng`; `wss://` shares the transport's TLS setup and IP-literal
  rejection. The client stays in `wei_eio`; extraction to a second `lantern`
  package is deferred until a second real consumer exists.
- Fixed the [SIWE](camavel-overlay.md) nonce replay finding: verification now
  atomically claims the nonce through a required server-side `claim_nonce`
  callback with set-if-absent semantics and a TTL before any message check. A
  claim failure fails closed, and tests cover sequential and concurrent replays
  with cookie, in-memory, SQLite, and PostgreSQL database session stores.
- Added [WebSocket subscriptions](watchers.md): `Wei.Subscription` and
  `Rpc.Subscribe`/`Rpc.Unsubscribe` codecs for `newHeads` and `logs`, optional
  `~websocket` endpoints on `Watch.blocks` and `Watch.logs`, reconnects with
  exponential backoff and jitter, backfill from the last seen block, overlap
  deduplication, and `eth_unsubscribe` on stop. Polling remains the source of
  truth and the subscription transport cannot weaken the reorg guarantees.

- Started the [Camavel overlay](camavel-overlay.md): added
  `Wei_camavel.Contracts` custom codecs for addresses, hashes, and uint256
  values with round-trip fixtures, and `Wei_camavel.Config` for `WEI_RPC_URLS`,
  `WEI_CHAIN_ID`, `WEI_SIWE_DOMAIN`, and keystore-file signer configuration.
  The overlay is a separate Dune project, pinned against Camavel commit
  `65a58d7`, and is not published to opam.
- Added [Sign-In with Ethereum](camavel-overlay.md) to the overlay:
  single-use session nonces, `POST /siwe/nonce`, `POST /siwe/verify`, Camavel
  CSRF and rate limits, EIP-4361 field and time checks, EIP-1271 contract
  wallets through `Wei_eio.Eip1271`, wallet linking to existing accounts, and
  session regeneration. Added `Wei_eio.Siwe` for the pure challenge checks.
- Added the [event indexer](camavel-overlay.md): a per-contract cursor table
  with PostgreSQL and SQLite migrations, a `Without_overlapping` cron task that
  enqueues a durable job, bounded log ranges, exactly-once application and
  cursor movement in one transaction, follow-up jobs through `available_at`,
  finalized indexing by default, and a reorg walk that calls `on_revert` for
  orphaned blocks. Added a sample application test that logs in with a linked
  wallet and survives an indexer restart and reorganization.
- Added the [signers](signers.md) interface and local key signer:
  `Signer.payload`, the canonical `Signer.digest` for transactions, EIP-191
  messages, EIP-712 typed data, and EIP-7702 authorizations, and
  `Local_signer` with RFC 6979 deterministic signing, a Bigarray key, and
  best-effort disposal. Added `Signature.secret_key_to_bytes` as the explicit
  export path.
- Added the [keystore v3](signers.md) sublibrary: scrypt and PBKDF2 through
  `kdf`, AES-128-CTR through `mirage-crypto`, a constant-time MAC through
  `eqaf`, bounded parsing and KDF work limits, clear errors, decryption to a
  `Local_signer`, and caller-supplied encryption entropy. Added the published
  `KeyStoreTests` vectors and the wrong-password, tampering, and round-trip
  tests.
- Added the [KMS helpers](signers.md): strict DER parsing, low-s
  normalization, recovery-parity discovery by trial recovery, and a
  `Signer.t` adapter. A simulated KMS test signs with an external key, returns
  DER, recovers the address, and attaches a valid EIP-1559 transaction
  signature. No network client was added.

- Added [typed bindings, events, and TypeScript](bindings.md): the
  `wei-bindgen` generator with four input formats, typed calls with a
  mutability index, generated event filters and decoders, generated custom
  error decoding, the viem TypeScript emitter, and the optional
  `%wei.contract` ppx.
- Added `Wei.Call`, `Wei.Contract`, `Wei.Event`, and `Abi.decode_tuple`.
- Added generated-binding coverage for ERC-20, ERC-721, ERC-1155, a Uniswap V3
  pool and router, Multicall3, a proxy admin, a transparent proxy, and a small
  event/error ABI.
- Added cram compile-fail tests for the four rejected programs in the plan, a
  viem type-check CI job, and an Anvil end-to-end test that reads a balance,
  writes a transfer, filters and decodes a log, and decodes a custom revert.

- Added the [Anvil differential suite](differential.md), a Foundry CI job, and
  the new Eio, HTTP, TLS, and URI lower bounds in the oldest-dependencies job.
- Added [polling watchers](watchers.md): block delivery, parent-hash reorg
  detection with a bounded history, log polling with `Added` and `Removed`,
  bounded backfills, and switch-based cancellation.
- Added [provider, nonce manager, and wallet](provider.md): chain-checked
  provider, typed requests, Multicall over `eth_call`, receipt polling with
  confirmations, a per-address nonce manager with resync, and the write
  pipeline behind a caller-provided signer.
- Added [Eio transports](transport.md): cohttp-eio HTTP, tls-eio with system
  certificates, endpoint labels that never carry a URL, transport-only
  fallback with health ranking, and exponential retry with jitter and
  `Retry-After`.
- Added the [RPC types and Multicall](rpc.md): typed request GADT, block, log,
  receipt, fee-history, and transaction codecs, the shared error taxonomy,
  recorded JSON fixtures, and the Multicall3 applicative with `aggregate3` and
  `aggregate3Value`.
- Applied the M2 idiom review follow-up: SIWE duplicate optional fields report
  `Duplicate_field`; decimal parsing in `U256`/`I256` is capped at 78 digits;
  `Typed_data.of_json` enforces `max_depth` on structs; the provably safe
  partial extractions use a private `Internal.ok` helper; and the `Abi`
  witness and `params` list-sugar invariants plus the arithmetic exception
  contract are documented.

## 2026-12-08

- Added the repository structure and the [package boundaries](package-boundaries.md).
- Implemented the [M1 core primitives](core-primitives.md): hex, Keccak, hashes,
  addresses, U256 and I256, units, RLP, and secp256k1 signatures.
- Applied the [pre-M2 hardening](hardening.md) from the M1 re-review: a higher
  default RLP item limit, reproducible QCheck properties, atomic context
  randomization, the security policy, nightly decoder fuzzing, and the
  clean-switch closure fix.
- Added the [typed ABI codec](abi.md): GADT witnesses, strict head/tail
  encoding and decoding, canonical type strings, selectors, events, and
  standard revert decoding, with `ethereum/tests` ABITests vectors.
- Added [ABI JSON and contract descriptions](abi-json.md): bounded parsing of
  functions, events, errors, constructors, fallback, and receive entries;
  canonicalization of aliases, tuples, and arrays; and independent fixtures.
- Added [transactions and signatures](transactions.md): legacy, EIP-155,
  EIP-2930, EIP-1559, EIP-4844 envelopes, EIP-7702 authorizations, strict
  decoding, the 65-byte signature format, and `ethereum/tests`
  `TransactionTests` conformance.
- Added [EIP-191 and EIP-712 messages](messages.md): personal signing, a typed
  EIP-712 API over ABI records, and a bounded dynamic `eth_signTypedData_v4`
  parser, with EIP-712 reference and ethers vectors.
- Added [SIWE messages](siwe.md): strict EIP-4361 formatting and parsing,
  EIP-191 hashing, signing, signature verification, and the canonical
  `service.org` reference vector.
- Gave every domain its own libsecp256k1 signing context via `Domain.DLS`,
  removing concurrent use of one context; `Signature.randomize` now seeds the
  calling domain and future domains.

