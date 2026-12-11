# Changelog

## 0.1.0

The first release of `wei`, `wei_eio`, and `wei_ppx`. It is prepared but not
tagged: the tag, GitHub release, and opam submission wait for the seven release
gates in `docs/knowledge/release-gates.md`.

### Release preparation

- Set the shared version to `0.1.0` for `wei`, `wei_eio`, and `wei_ppx`; the
  generated opam files are committed.
- Added `RELEASE_NOTES.md` and `RELEASE.md` with the annotated-tag,
  `dune-release`, GitHub release, and opam submission commands.
- Kept `wei_camavel` out of the 0.1.0 release until Camavel is in opam.
- Verified the nightly fuzz and `ocaml-evm` crosscheck workflows by manual
  dispatch; the fuzz run contributed 60 seconds to the gate 3 total.
- Recorded the independent gate 6 review findings (F1 through F5) and marked
  the release blocked. The security fixes are owned separately; no tag, GitHub
  release, or opam submission was created.

### Gate 6 security fixes

- Fixed `Wei_eio.Eip1271` to send the raw four-byte `0x1626ba7e` selector
  instead of the ten-byte ASCII string, and to accept only a 32-byte return
  value that is the magic value followed by 28 zero bytes. Added literal
  calldata, echoed-input, non-zero-padding, short-return, reversion, correct
  wallet, and Anvil contract-wallet tests.
- Bounded the EIP-712 encoder. Type hashes are computed once per document for
  the dynamic API and once per record for the typed API, custom types resolve
  to definition indices at parse time, and array dimensions are capped at
  `max_depth` and reversed once at parse time. A 1 MiB document with many
  struct instances drops from minutes to under a second, and the former
  many-dimension input is rejected immediately.
- Added a `max_scrypt_rp_memory` limit (1 MiB by default) for scrypt
  `128 * r * p` working memory in `wei.keystore`, in addition to the existing
  `n * 128 * r` bound. Common `n=262144, r=8, p=1` keystores still parse.
- Corrected `SECURITY.md`, the README, and the knowledge bundle where their
  claims were stronger than the code: high-s 65-byte message signatures, RPC
  response decoder limits and JSON nesting, scrypt memory, and stale milestone
  and provider wording. The unaudited status is unchanged.

### Gate 6 security fixes

- Fixed `Wei_eio.Eip1271` to send the raw four-byte `0x1626ba7e` selector
  instead of the ten-byte ASCII string, and to accept only a 32-byte return
  value that is the magic value followed by 28 zero bytes. Added literal
  calldata, echoed-input, non-zero-padding, short-return, reversion, correct
  wallet, and Anvil contract-wallet tests.
- Bounded the EIP-712 encoder. Type hashes are computed once per document for
  the dynamic API and once per record for the typed API, custom types resolve
  to definition indices at parse time, and array dimensions are capped at
  `max_depth` and reversed once at parse time. A 1 MiB document with many
  struct instances drops from minutes to under a second, and the former
  many-dimension input is rejected immediately.
- Added a `max_scrypt_rp_memory` limit (1 MiB by default) for scrypt
  `128 * r * p` working memory in `wei.keystore`, in addition to the existing
  `n * 128 * r` bound. Common `n=262144, r=8, p=1` keystores still parse.
- Corrected `SECURITY.md`, the README, and the knowledge bundle where their
  claims were stronger than the code: high-s 65-byte message signatures, RPC
  response decoder limits and JSON nesting, scrypt memory, and stale milestone
  and provider wording. The unaudited status is unchanged.

### M7 documentation and examples

- Documented every public value in `wei`, `wei_eio`, `wei_ppx`, and
  `wei_camavel` so `dune build @doc` is clean.
- Added the read-only Camavel token balance example in
  `overlays/wei_camavel/example`, built by the overlay CI job, with an Anvil
  run recipe and recorded evidence.
- Updated the root README, `llms.txt`, package guides, and the knowledge
  bundle for the conformance, fuzzing, crosscheck, example, and release-gate
  surfaces.
- Reviewed the `SECURITY.md` threat model and made the unaudited, pre-release
  notice explicit for gate 7.
- Verified the dependency lower bounds in the OCaml 5.2 `wei-lower` switch.

### M7 conformance and fuzzing

- Expanded the Anvil differential suite to submit and compare transaction types
  0, 1, 2, and 4, including the node's transaction object, recovered sender,
  access list, authorization list, hash, and receipt status.
- Added [`packages/wei/test/fixtures/CONFORMANCE.md`](packages/wei/test/fixtures/CONFORMANCE.md),
  the explicit skip list for the pinned `ethereum/tests` subsets, with the
  execution-layer, EC-recovery, and other-network chain-id reasons.
- Added the `WEI_CONFORMANCE_REPORT` report mode to the transaction conformance
  runner so the checked-in skip list can be regenerated.
- Expanded the decoder fuzz harness to 63 entries covering every public string,
  byte, and JSON decoder, with a corpus of valid encodings, generated JSON, and
  a one-second smoke run in the normal test suite.
- Changed the nightly fuzzing workflow to a one-hour budget and to accumulate
  successful CPU time across runs in the Actions cache. Gate 3 is not met until
  the total reaches 24 hours.
- Added the nightly `ocaml-evm` crosscheck in a dedicated opam switch, with a
  pinned upstream commit and comparisons for hex, quantities, addresses, U256,
  hashes, Keccak, and ABI types, selectors, encoding, and decoding.
- Added [conformance](docs/knowledge/conformance.md),
  [fuzzing](docs/knowledge/fuzzing.md), [crosscheck](docs/knowledge/crosscheck.md),
  and [release gate](docs/knowledge/release-gates.md) notes.

### M3b WebSocket

- Added a private RFC 6455 WebSocket client to `wei_eio`: the opening
  handshake, masked text and binary frames, fragmentation, ping and pong, close
  with a reason, and bounded frames and messages. Client masks come from
  `Mirage_crypto_rng`, not `Random`, and `wss://` reuses the transport TLS
  setup, including the IP-literal rejection rule.
- Moved the TLS trust-store and flow helpers into the private `ws_tls` module
  so the HTTP transport and the WebSocket client cannot drift.
- Added `Wei.Subscription` and the `Rpc.Subscribe` and `Rpc.Unsubscribe`
  requests for `newHeads` and `logs`, with the `eth_subscription` notification
  decoder.
- Made `Transport.https` a transparent alias for `Tls.Config.client`, so
  `Watch.websocket` accepts the same TLS configuration as `Transport.http`.
- Added optional `~websocket` endpoints to `Watch.blocks` and `Watch.logs`.
  A notification wakes the poller. A dropped connection reconnects with
  exponential backoff and jitter, backfills from the last seen block, and
  deduplicates the overlap by block hash and log index. `Removed` still comes
  from the polling parent-hash check, and polling continues when the
  subscription transport fails.
- Added an in-process fake WebSocket server and fault, deduplication,
  reorg-during-outage, failed-subscription, `newHeads`, and unsubscribe tests.

### M6 Camavel overlay

- Added `wei_camavel` as a separate Dune project that depends on `wei`,
  `wei_eio`, and Camavel. It targets OCaml 5.5 and is not published to opam
  until Camavel is.
- Added `Wei_camavel.Contracts`: `Contract.custom` codecs for EIP-55
  addresses, lowercase hashes, and canonical decimal-string uint256 values,
  with a round-trip fixture for each codec.
- Added `Wei_camavel.Config`: `WEI_RPC_URLS` as redacted ordered endpoints,
  a required positive `WEI_CHAIN_ID` checked against `eth_chainId` at startup,
  `WEI_SIWE_DOMAIN` required in production, and an optional
  `WEI_SIGNER_KEYSTORE` and `WEI_SIGNER_PASSWORD_FILE` pair. Raw private-key
  environment variables are rejected.
- Added `Wei_camavel.Siwe`: `POST /siwe/nonce` and `POST /siwe/verify` with a
  single-use session nonce, Camavel CSRF and per-IP rate limits, EIP-4361
  domain, URI, chain, nonce, and time-window checks, key recovery, EIP-1271
  contract-wallet verification, wallet linking to an existing account, and
  session regeneration. Wallet-only registration is not implemented.
- Fixed the gate 6 SIWE replay finding. Verification now atomically claims the
  nonce in a required `claim_nonce` callback with set-if-absent semantics and a
  TTL before any message check, so a captured pre-login cookie, message, and
  signature cannot be replayed during the nonce TTL, including two concurrent
  verifies. A claim store error fails closed. The tests cover sequential and
  concurrent replays with the cookie, in-memory, SQLite, and PostgreSQL
  database session stores.
- Added `Wei_eio.Siwe` challenge verification, `Wei_eio.Eip1271` provider calls
  for `isValidSignature(bytes32,bytes)`, and `Wei_eio.Reorg` for the canonical
  cursor check and orphaned parent walk.
- Added `Wei_camavel.Indexer`: a per-contract cursor with block number and
  hash, PostgreSQL and SQLite migrations, a `Without_overlapping` cron task,
  durable jobs, bounded log ranges, exactly-once application and cursor
  movement in one transaction, `available_at` follow-up jobs, finalized
  indexing by default, and an `on_revert` reorg walk.
- Added a sample application test that logs in with a linked wallet and whose
  indexer survives a restart and a reorganization.
- Added a CI overlay job that pins Camavel at commit
  `65a58d7b90b96c7f2791a5d08667b85ac281cc79` and builds and tests the overlay
  against the installed `wei` packages.

### M5 signers

- Added `Wei.Signer`: a payload-based signing interface over unsigned
  transactions, EIP-191 messages, EIP-712 typed data, and EIP-7702
  authorizations, with the canonical digest for each payload.
- Added `Wei.Local_signer`: deterministic RFC 6979 signing over the existing
  libsecp256k1 binding, a Bigarray key overwritten by `dispose`, serialized
  signing and disposal, and a redacted printer.
- Added `Signature.secret_key_to_bytes` as the explicit key export path.
- Added `wei.keystore`: Ethereum keystore v3 JSON with scrypt and PBKDF2,
  AES-128-CTR, a constant-time Keccak MAC check, bounded parsing and KDF work
  limits, clear errors for unsupported versions and parameters, decryption to
  a `Local_signer`, and encryption with caller-supplied IV, salt, and id.
- Added `mirage-crypto`, `kdf`, and `eqaf` to the `wei` package dependencies.
- Added the published `KeyStoreTests` vectors for scrypt and PBKDF2, plus
  wrong-password, tampered MAC, tampered ciphertext, stored-address, and
  round-trip tests.
- Added `Wei.Kms`: strict DER signature parsing, low-s normalization,
  recovery-parity discovery by trial recovery, and a `Signer.t` adapter for a
  caller-supplied DER-producing signer. No network KMS client is included.
- Added a simulated KMS test that signs with an external key, returns a DER
  signature, recovers the correct address, and produces a valid EIP-1559
  transaction signature.

### M4 typed bindings

- Added `Wei.Call` and `Wei.Contract`: typed calls with a target, selector,
  deferred encoder, return decoder, and a mutability index. `Wei_eio.Provider.read`
  accepts only view and pure calls; `Wallet.write` accepts only nonpayable and
  payable calls; `Wallet.write_payable` accepts only payable calls. `Wei_eio`
  now exposes `Provider_core` so the wallet's provider type is nameable, and
  `Wallet.write_builder` keeps the low-level transaction escape hatch.
- Added `Wei.Event` with topic checks, indexed value and hash decoding,
  non-indexed data decoding, and filter topic construction.
- Added `Wei.Abi.decode_tuple` for function outputs, event data, and custom
  error payloads that contain several values.
- Added the `wei-bindgen` generator with `ocaml` and `typescript` subcommands.
  It accepts a plain ABI array, Foundry and Hardhat artifacts, and solc
  standard JSON. The OCaml output covers typed calls, event modules with
  `filter` and `decode`, generated error types with `decode_error`, overload
  suffixing, reserved-word renaming, anonymous positional fields, and runtime
  tuple and fixed-array length checks.
- Added the TypeScript emitter with optional address maps and a `--check`
  stale-output mode. CI type-checks the emitted `const` ABI against viem.
- Added the optional `%wei.contract "abi/erc20.json"` ppx in the
  `wei_ppx.ppx` sublibrary, with `(preprocessor_deps)` rebuilds. The package
  name stays `wei_ppx`.
- Added binding corpora for ERC-20, ERC-721, ERC-1155, Uniswap V3 pool and
  router, Multicall3, ProxyAdmin, TransparentUpgradeableProxy, and an event
  and error ABI.
- Added cram compile-fail tests for the four rejected programs in the plan and
  an Anvil end-to-end test that reads a generated ERC-20 balance, writes a
  transfer, filters and decodes a log, and decodes a custom revert.

### M3 RPC core

- Added `Wei.Rpc`, a typed request GADT with pure encoders and decoders for
  `eth_chainId`, `eth_blockNumber`, `eth_getBalance`,
  `eth_getTransactionCount`, `eth_gasPrice`, `eth_feeHistory`, `eth_call`,
  `eth_estimateGas`, `eth_sendRawTransaction`,
  `eth_getTransactionByHash`, `eth_getTransactionReceipt`, `eth_getLogs`,
  `eth_getBlockByNumber`, and `eth_getBlockByHash`.
- Added `Wei.Block`, `Wei.Log`, `Wei.Receipt`, `Wei.Rpc.Fee_history`,
  `Wei.Rpc.Transaction`, and `Wei.Rpc.Call` with recorded JSON fixtures.
- Added `Wei.Error` with transport, JSON-RPC, revert, decode, encode, and
  signer cases, endpoint labels that never carry a URL, and a retryability
  predicate.
- Added `Wei.Multicall`, an applicative Multicall3 encoder and decoder with
  `aggregate3`, `aggregate3Value`, per-call outcomes, revert classification,
  and a value-overflow error.

### M3 Eio transport

- Added `Wei_eio.Transport`: cohttp-eio HTTP, tls-eio with system
  certificates, `of_fun` mocks, transport-only fallback with optional health
  ranking, and exponential retry with deterministic jitter and `Retry-After`.
- Added response size limits, per-attempt timeouts, and endpoint labels that
  never carry a URL.
- Added `wei_eio` dependencies on Eio 1.6, cohttp-eio, tls-eio, ca-certs,
  domain-name, mirage-crypto-rng, uri, and yojson.

### M3 provider and wallet

- Added `Wei_eio.Provider` with a chain id check at startup, typed requests,
  block-tag reads, Multicall3 over `eth_call`, receipt polling with
  confirmations, and already-known raw transaction handling.
- Added `Wei_eio.Nonce`, a per-address nonce manager with one mutex per
  address, pending-nonce reads, local advancement, and one resync and retry
  after a nonce error. The documentation states that several processes sharing
  one key need external coordination.
- Added `Wei_eio.Wallet`, a write pipeline with a caller-provided signer. It
  reserves a nonce, builds, signs, and submits a transaction, and treats an
  already-known submission as success.
- Added provider and wallet tests with a mock transport, a fake signer, and
  concurrent nonce allocation.

### M3 watchers

- Added `Wei_eio.Watch.blocks`, a polling block watcher with a bounded header
  history, parent-hash reorg detection, and replacement re-emission.
- Added `Wei_eio.Watch.logs`, a polling log watcher with `Log.Added` and
  `Log.Removed`, reorg detection against the last processed block, bounded
  backfills, and the `reorg_depth` limit.
- Added deterministic fake-chain tests for normal delivery, a block reorg, and
  a log reorg.

### M3 Anvil differential and release metadata

- Added an Anvil differential suite covering chain reads, a contract call,
  Multicall3 `aggregate3` and `aggregate3Value`, block reads by number and
  hash, receipts, and logs. It is gated on `anvil` or `ANVIL_BIN` and accepts
  `WEI_ANVIL_URL`.
- Added a CI job that installs Foundry and runs the differential suite.
- Extended the oldest-dependencies job to pin the new Eio, HTTP, TLS, and URI
  lower bounds.
- Updated the README, `wei_eio` README, knowledge bundle, and package metadata
  for the completed M3 surface.

### M1 core primitives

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
  results; argument slots are accumulated in reverse before a single copy; and
  `equal` and `Format` printers were added for the public value types.
- Give every domain its own libsecp256k1 signing context through `Domain.DLS`.
  Concurrent signing in several domains no longer shares one context.
  `Signature.randomize` now seeds the calling domain's context and records the
  seed for domains created later; existing domains keep their own contexts.

### M2 idiom review follow-up

- `Siwe` now reports `Duplicate_field` when an optional field appears twice,
  including a second `Resources` section, and no longer carries the dead
  timestamp comparison. `Out_of_order` remains for a new field that appears
  before an earlier one.
- `U256.of_string` and `I256.of_string` cap decimal input at 78 digits, with
  one optional leading sign for `I256`, and return `Out_of_range` for overlong
  input before `Z.of_string` runs. The 66-character hexadecimal cap is
  unchanged.
- `Typed_data.of_json` enforces `max_depth` on struct nesting, matching
  `of_string`, with a deep-chain boundary test.
- Replaced the library's provably safe `Result.get_ok` and `assert false` sites
  with the private `Internal.ok` helper, whose contract requires the caller to
  prove that the error branch is unreachable.
- Documented the `Abi` witness invariant and that invalid witnesses return
  `Invalid_bits` or `Invalid_fixed_bytes` from `encode` and `decode`, and
  documented that opening `Abi` shadows list literals through the `params`
  constructors.
- Recorded the owner decisions to keep the checked-arithmetic exception
  contract with `Result` boundary parsers and to keep the `Abi.params` list
  sugar. A result-returning division variant and distinct `Nil`/`Cons`
  constructors are possible later additions, not part of this release.
