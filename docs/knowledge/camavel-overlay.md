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
reports the endpoint count and never a URL. `Config.transport` labels endpoints
`rpc-1`, `rpc-2`, and so on so transport errors do not carry an API key.
`Config.provider` passes the expected chain id to `Wei_eio.Provider.create`, so
a mismatch fails once at startup.

## Build

Camavel is pinned to commit `65a58d7b90b96c7f2791a5d08667b85ac281cc79` for the
overlay work. CI clones that commit, pins the packages with opam, builds them,
and then builds the overlay against the installed `wei` packages. Locally:

```sh
dune build @install
(cd "$CAMAVEL_ROOT" && dune build @install)
CAMAVEL_ROOT="$CAMAVEL_ROOT" ./scripts/check-overlay.sh
```

`wei_camavel` is not published to opam until Camavel is.
