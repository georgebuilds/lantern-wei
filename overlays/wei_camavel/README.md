# wei_camavel

Optional [Camavel](https://github.com/georgebuilds/camavel) integration for
`wei`.

This package is the only package in this repository that may depend on
Camavel. It is a separate Dune project so that Camavel's OCaml 5.5 requirement
and its dependencies do not affect the standalone packages. It is not published
to opam until Camavel is.

## Contents

- `Wei_camavel.Contracts`: `Camavel_shared.Contract.custom` codecs for
  `Wei.Address.t`, `Wei.Hash.t`, and `Wei.U256.t`, with a round-trip fixture
  for each codec.
- `Wei_camavel.Config`: `WEI_RPC_URLS`, `WEI_CHAIN_ID`, `WEI_SIWE_DOMAIN`, and
  the optional keystore-file signer configuration.
- `Wei_camavel.Siwe`: single-use SIWE sessions with linked-wallet login.
- `Wei_camavel.Indexer`: a reorg-aware, exactly-once event indexer.
- `example/token_balance.ml`: a read-only Camavel page that shows an ERC-20
  balance through `Wei_eio.Provider.read`. See its
  [README](example/README.md) for the Anvil recipe.

## Configuration

| Variable | Meaning |
| --- | --- |
| `WEI_RPC_URLS` | Required ordered comma-separated `http` or `https` endpoints |
| `WEI_CHAIN_ID` | Required positive decimal chain id |
| `WEI_SIWE_DOMAIN` | Required in production; a bare authority such as `app.example.com` |
| `WEI_SIGNER_KEYSTORE` | Optional keystore v3 JSON path |
| `WEI_SIGNER_PASSWORD_FILE` | Required with the keystore path |

`WEI_RPC_URLS` is held as `Camavel_http.Secret.t` values and never printed.
Raw private keys in the environment are not supported: use a keystore file or a
KMS outside this package.

## Copy the fixtures

Camavel's contract generator checks each `Contract.custom` value against a
fixture. Copy `test/fixtures/contracts/wei` into the application's fixtures
directory before running `Contract_ts.generate`:

```sh
cp -R overlays/wei_camavel/test/fixtures/contracts/wei /path/to/app/test/fixtures/contracts/
```

## Build

Camavel is not in opam yet. Build a Camavel checkout, then run:

```sh
dune build @install
(cd "$CAMAVEL_ROOT" && dune build @install)
CAMAVEL_ROOT="$CAMAVEL_ROOT" ./scripts/check-overlay.sh
```

CI pins Camavel at commit `65a58d7b90b96c7f2791a5d08667b85ac281cc79`.
