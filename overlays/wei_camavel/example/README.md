# Token balance page

A small read-only Camavel application that shows an ERC-20 balance. It is the
application required by the `0.1.0` release path: Camavel serves the HTML page
and `wei_eio.Provider.read` performs the typed `balanceOf` call.

The page is intentionally read-only. It does not take a private key, does not
build a transaction, and does not expose a write route.

## Configuration

| Variable | Meaning |
| --- | --- |
| `WEI_RPC_URL` | Required JSON-RPC endpoint |
| `WEI_CHAIN_ID` | Optional expected chain id; a mismatch fails at startup |
| `WEI_TOKEN` | Required ERC-20 contract address |
| `WEI_HOLDER` | Required account whose balance is shown |
| `PORT` | Optional loopback port, default `8080` |

## Run against Anvil

Build the root packages and the overlay first:

```sh
dune build @install
CAMAVEL_ROOT=/path/to/camavel ./scripts/check-overlay.sh
```

Deploy the test token from the differential fixtures and start the page:

```sh
anvil --host 127.0.0.1 --port 8545 --chain-id 31337

BYTECODE=$(cat packages/wei_eio/test/contracts/test_token.creation.hex)
SUPPLY=$(cast to-uint256 1000000000000000000000000 | cut -c3-)
cast send --rpc-url http://127.0.0.1:8545 \
  --private-key 0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80 \
  --create "${BYTECODE}${SUPPLY}"

OCAMLPATH="$PWD/_build/install/default/lib:$CAMAVEL_ROOT/_build/install/default/lib" \
WEI_RPC_URL=http://127.0.0.1:8545 WEI_CHAIN_ID=31337 \
WEI_TOKEN=0x5FbDB2315678afecb367f032d93F642f64180aa3 \
WEI_HOLDER=0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266 \
PORT=8080 \
  dune exec --root overlays/wei_camavel example/token_balance.exe
```

The page at <http://127.0.0.1:8080/> renders:

```text
Chain id: 31337
Token: 0x5FbDB2315678afecb367f032d93F642f64180aa3
Holder: 0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266
1000000000000000000000000
```

The amount is read through the generated-style typed call, then ABI-decoded as
`uint256`. `/healthz` returns `ok` for a readiness probe. Every other route is
`404`.

The overlay CI job builds the example as part of `@all`, so a change to the
public `wei` or `Camavel_http` interfaces cannot leave it stale.
