---
type: "architecture"
title: "Example Token Balance Application"
description: "The read-only Camavel page that exercises the release path."
tags: ["example", "camavel", "release", "application"]
status: "stable"
---

# Example Token Balance Application

The first release path needs one real application that uses the packages. The
example in `overlays/wei_camavel/example/token_balance.ml` is a small read-only
Camavel page:

- `Camavel_http.Server` serves the page and a `/healthz` route;
- `Camavel_html` renders the HTML;
- `Wei_eio.Provider.read` makes the typed `balanceOf(address)` call;
- `Wei.Abi` encodes the selector and argument and decodes the `uint256` result.

It reads `WEI_RPC_URL`, `WEI_TOKEN`, `WEI_HOLDER`, and an optional
`WEI_CHAIN_ID`. It never takes a key and has no write route. The overlay
`@all` target builds it, so it is checked by the overlay CI job.

## Evidence

The application was run against Anvil 1.10.1 with the `WeiTestToken` fixture:

```text
token=0x5fbdb2315678afecb367f032d93f642f64180aa3
GET / -> 200
<p id="balance" data-testid="balance">1000000000000000000000000</p>
```

Run it with the recipe in `overlays/wei_camavel/example/README.md`.
