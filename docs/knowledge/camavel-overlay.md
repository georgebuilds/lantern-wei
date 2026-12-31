---
type: "architecture"
title: "Camavel Overlay"
description: "Contracts, configuration, SIWE sessions, and the event indexer in wei_camavel."
tags: ["architecture", "camavel", "overlay", "m6"]
status: "draft"
---

# Camavel Overlay

`wei_camavel` is the optional Camavel integration. It lives in
`overlays/wei_camavel` as a separate Dune project, because Camavel requires
OCaml 5.5 and the standalone packages do not. The overlay depends on `wei`,
`wei_eio`, and Camavel; the standalone packages cannot see it. Camavel is not
in opam yet, so the overlay is not released and does not block the first `wei`
release.

The overlay budget is about 1,000 lines. Logic that does not need Camavel
belongs in `wei` or `wei_eio`.

## Contracts

`Camavel_shared.Contract` has no 256-bit integer and no Ethereum primitives.
`Wei_camavel.Contracts` supplies `Contract.custom` values:

| Value | Wire form | Why |
| --- | --- | --- |
| `address` | EIP-55 checksummed string | `Wei.Address.t` is abstract |
| `hash` | lowercase `0x` hexadecimal | 32 bytes, canonical text |
| `uint256` | canonical decimal string | JSON numbers lose precision above 2^53 |

Each custom contract names a fixture under `wei/`. Copy
`overlays/wei_camavel/test/fixtures/contracts/wei` into the application's
fixtures directory so `Contract_yojson.verify_custom_fixtures` can perform the
decode, encode, and re-parse round trip. The decoder rejects non-canonical
input, so a lowercase address or a `0x` uint256 is a contract error rather than
a silently different value.

## Configuration

`Wei_camavel.Config` decodes through `Camavel.Config.Source`, so applications
compose it with their own decoder and receive `Boot_error.issue` values.

| Variable | Meaning |
| --- | --- |
| `WEI_RPC_URLS` | Required ordered comma-separated `http` or `https` endpoints. Held as redacted secrets |
| `WEI_CHAIN_ID` | Required positive decimal chain id. Startup fails when `eth_chainId` differs |
| `WEI_SIWE_DOMAIN` | Required in production, optional elsewhere. A bare authority such as `app.example.com` |
| `WEI_SIGNER_KEYSTORE`, `WEI_SIGNER_PASSWORD_FILE` | Optional, configured together |

Raw private keys in `WEI_PRIVATE_KEY` or `WEI_SIGNER_PRIVATE_KEY` are rejected
with the `raw_private_key_unsupported` code. A signer is a keystore file and a
password file, because environment variables leak through process listings and
crash dumps.

RPC URLs are wrapped in `Camavel_http.Secret.t`; the configuration printer
reports the endpoint count and never a URL. Both startup `WEI_RPC_URLS`
validation errors and `Config.transport` label endpoints `rpc-1`, `rpc-2`, and
so on so configuration and transport errors do not carry an API key or
credential. `Config.provider` passes the expected chain id to
`Wei_eio.Provider.create`, so a mismatch fails once at startup.

## Sign-In with Ethereum

`Wei_camavel.Siwe` implements the EIP-4361 server flow:

1. `POST /siwe/nonce` stores a 128-bit random nonce and its creation time in the
   Camavel session under `_wei_camavel.siwe.pending`.
2. The browser signs the canonical message that names that nonce.
3. `POST /siwe/verify` reads the pending state, rejects an expired nonce, and
   atomically claims the nonce in the application's server-side claim store
   before parsing the message or checking its signature. The claim has
   set-if-absent semantics and a TTL, so a captured pre-login cookie, message,
   and signature cannot be replayed, including two concurrent verifies. It then
   verifies the domain, scheme (derived from the configured URI, with an
   omitted first-line scheme defaulting to `https` per EIP-4361), URI, chain id,
   nonce, issued-at, expiration, and not-before fields, and the signature.

Ordinary signatures go through `Wei.Siwe.verify`. A recovery mismatch or an
unparseable signature falls back to `Wei_eio.Eip1271.verify`, which sends the
raw four-byte `0x1626ba7e` selector to `isValidSignature(bytes32,bytes)` and
accepts only a 32-byte return value that is the magic value followed by 28 zero
bytes. Both routes use `Camavel_http.Csrf.Enforce`; the handler checks the
session token against `Config.allowed_origins`, and Camavel rate limits run as
route middleware (30 nonces and 20 verifications per minute per client IP by
default). From Camavel 0.3.2, IPv6 clients in one `/64` network share a limit.

On success the session ID and CSRF secret rotate and the principal is set. An
authenticated session links the wallet to its existing account. An
unauthenticated session logs in only when `accounts.find_principal` already
owns the wallet; an unlinked wallet is rejected. Wallet-only registration waits
for a Camavel principal model that makes the email optional. Placeholder emails
are deliberately not invented.

The application supplies `accounts` and the required `claim_nonce` callback,
because only it knows its tables and transaction boundaries. The claim store
must be server-side and atomic: a mutex-guarded table is enough for one process,
and a unique nonce key with `ON CONFLICT DO NOTHING` supports several. There is
no session-only fallback; a missing or failing store rejects the login. The
`Wei_eio` module takes the pending nonce time and the current time as values, so
the overlay owns the clock and the network stays injected.

## Event indexer

`Wei_camavel.Indexer` keeps one cursor row in `wei_indexer_cursors` for each
named indexer and contract, with the last processed block number and hash. Copy
one of the shipped migrations into the application:

- `overlays/wei_camavel/migrations/0001_create_wei_indexer_cursors.sql` for
  PostgreSQL;
- `overlays/wei_camavel/migrations/0001_create_wei_indexer_cursors.sqlite.sql`
  for SQLite.

`Indexer.make` takes a provider, a contract, a generated event module, an
`on_event` handler, and an `on_revert` handler. The every-minute cron task uses
`Without_overlapping` and enqueues the durable job. The job fetches a bounded
range with `eth_getLogs`, re-verifies the canonical parent anchor, the range-end
hash, and every returned log's block hash (rebuilding the plan up to three times
if a reorganization landed during `eth_getLogs`), decodes each log, and runs
`on_event` and the cursor upsert inside one transaction. A repeated job reads
the advanced cursor and does not apply the events again. If the header at the
end of the range is unavailable, the job returns an error before applying any
events or reverts.

The job enqueues its successor with `available_at = now + poll_interval_s` when
it has not reached the target, so latency does not depend on the one-minute
cron resolution. Finalized blocks are the default target. With `Latest`, a
cursor hash that does not match the canonical block triggers a reorganization
walk: `Wei_eio.Reorg` follows the orphaned parent chain to the last common block,
calls `on_revert` for each orphaned block newest first, and reindexes the new
range. The PostgreSQL job takes an advisory transaction lock and re-reads the
cursor under `FOR UPDATE`; SQLite's immediate transactions serialize the same
check. A cursor that moved while the network reads ran aborts the job, so a
duplicate worker retries instead of applying events twice. Indexer SQL queries
are registered lazily with `Camavel_db.Query_registry` when an indexer is
constructed or run, so Camavel applications that link `wei_camavel` without the
indexer table still pass schema checks.

## Build

The overlay supports Camavel `>= 0.2.0` and `< 0.4.0`. The full suite passes on
0.2.0, 0.3.0, 0.3.1, and 0.3.2 with SQLite and PostgreSQL 16 and 19. The lower
bound is 0.2.0 because 0.1.1 does not have `Camavel_http.Secret`. The upper bound
excludes the next minor line, which can change public interfaces before 1.0.
Camavel releases its packages in lockstep, so all five dependencies use the same
range.

CI tests only the newest supported release. It pins Camavel 0.3.2 at commit
`60238f82e2f1b92a930649ac086fa3ac8e8d0e91`. CI clones that commit, pins the
packages with opam, builds them, and then builds the overlay against the
installed `wei` packages with OCaml 5.5.
The standalone packages retain their OCaml 5.2 floor and 5.2–5.5 CI matrix.

The overlay suite runs on SQLite and disposable PostgreSQL 16 and 19 services
in CI. It applies the shipped cursor migration, tests that a failed indexer
handler rolls back database writes and preserves the prior cursor, and proves a
retry can advance that cursor. The PostgreSQL 19 job also loads the migration
on PostgreSQL 16, dumps and restores a cursor above the 32-bit range, verifies
that a conflicting restore leaves the row intact, and advances the restored
cursor. The rehearsal uses fresh containers and volumes.

To run the overlay locally:

```sh
dune build @install
(cd "$CAMAVEL_ROOT" && dune build @install)
CAMAVEL_ROOT="$CAMAVEL_ROOT" ./scripts/check-overlay.sh
```

Set `CAMAVEL_TEST_PG_URL` to a disposable PostgreSQL instance to require the
PostgreSQL cases. `check-overlay.sh` reruns the tests on each invocation so it
can verify a fresh server at the same URL. Run
`./scripts/check-overlay-postgres-upgrade.sh` to rehearse the restore with Docker.

`wei_camavel` is not published to opam until Camavel is.
