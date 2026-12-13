# wei_eio

The Eio layer for `wei`: HTTP JSON-RPC transports, retries, fallback, the
provider, nonce manager, wallet, and polling and WebSocket watchers.

`Wei_eio.Transport` moves request bytes to response bytes. It does not know the
JSON-RPC method, so a mock built with `Transport.of_fun` behaves exactly like
the HTTP transport to the provider and the tests.

## HTTP

```ocaml
let transport =
  Wei_eio.Transport.http ~net:env#net ~clock:env#clock
    (Uri.of_string "https://rpc.example.org/key")

let retried =
  Wei_eio.Transport.retry ~clock:env#clock
    (Wei_eio.Transport.fallback [ primary; secondary ])
```

- `cohttp-eio` performs the HTTP request.
- `tls-eio` and system certificates from `ca-certs` perform HTTPS. The client
  initializes the process CSPRNG with `Mirage_crypto_rng_unix.use_default ()`
  when no generator is installed.
- A URL is never printed in an error. Each transport has an endpoint label,
  which defaults to the URI host.
- `timeout_s` bounds each attempt and `max_response_bytes` bounds the response
  body. The default limit is 16 MiB.
- An HTTPS endpoint must use a DNS hostname. IP literals are rejected because
  the current `tls-eio` interface cannot verify an IP address.
- `fallback` moves to the next endpoint on a transport error only. A JSON-RPC
  error is an answer. With `rank` (the default), a failing endpoint moves to
  the end of the list for the next request.
- `retry` retries timeouts, connection failures, HTTP 408, 429, and 5xx.
  Delays grow exponentially with deterministic jitter, and a numeric
  `Retry-After` is respected. A JSON-RPC rate-limit error is returned to the
  caller because the transport does not parse JSON-RPC bodies; receipt polling
  retries those errors. A revert or a decode failure is not retried.

## Boundaries

`wei_eio` may depend on Eio, HTTP, and TLS. It must not depend on Lwt, Async, or
Camavel, and it does not use Camavel in this milestone.

## Provider, nonce manager, and wallet

```ocaml
let provider =
  Wei_eio.Provider.create ~chain_id:(Z.of_int 1) transport
  |> Result.get_ok

let balance =
  Wei_eio.Provider.read provider (Erc20.balance_of token owner)
```

`Provider.create` checks `eth_chainId` before the provider is returned.
`Provider.read` takes a typed `Wei.Call.t`; `Provider.request_at` is the raw
`Rpc.request` variant with a block tag. For EIP-1898 state reads, call
`Provider.request_state provider ~block query` with a `Rpc.state_read`.
A hash selector can be built with `Rpc.State_block.by_hash`, and
`~require_canonical:true` asks the endpoint to check its canonical chain at
evaluation time. See the [provider guide](../../docs/knowledge/provider.md)
for selector, retention and fallback behavior.

`Provider.multicall` runs a
`Wei.Multicall.t` through `eth_call`, and `Provider.wait_for_receipt` polls
for a receipt with an optional confirmation count.

`Wei_eio.Nonce` keeps one mutex and one next nonce per address. `Wei_eio.Wallet`
uses it to reserve a nonce, build, sign, and submit a transaction. `Wallet.write`
takes a typed nonpayable or payable call and `Wallet.write_payable` requires a
value; `Wallet.write_builder` keeps the low-level transaction escape hatch. The
signer is a caller-provided record, so the wallet does not own key material.
Several processes sharing one key need external coordination; the local mutex
cannot see another process's sends.

## Watchers

`Wei_eio.Watch.blocks` polls headers and walks parent hashes to detect a reorg.
`Wei_eio.Watch.logs` polls `eth_getLogs` and emits `Log.Added` and
`Log.Removed`; it keeps a bounded history so an orphaned log is reported once.

Both watchers accept an optional `~websocket` endpoint:

```ocaml
let websocket =
  Wei_eio.Watch.websocket ~net:env#net ~clock:env#clock
    (Uri.of_string "wss://node.example/ws")

Wei_eio.Watch.logs ~sw ~clock ~websocket provider filter on_change
```

The client subscribes to `newHeads` or `logs` and wakes the poller when a
notification arrives. It reconnects with exponential backoff, backfills from the
last seen block, and suppresses a change that was already emitted for the same
block hash and log index. Polling still decides which blocks and logs are
canonical, so a subscription cannot weaken the reorg guarantees. If the
subscription transport fails, polling continues; the client retries in the
background.

The private `wei_eio_ws` library contains the RFC 6455 client. It is not public
API.

## Anvil differential suite

`test/test_anvil.ml` starts a local Anvil when `anvil` is on `PATH` or
`ANVIL_BIN` is set. It also accepts `WEI_ANVIL_URL` for an already running
node. The suite covers chain reads, a contract call, Multicall3 through
`aggregate3` and `aggregate3Value`, block reads by number and hash, a
transaction receipt, a log read, generated bindings, and signed transaction
types 0, 1, 2, and 4. For the typed transactions it compares the node's
transaction object, recovered sender, hash, access list, authorization list,
and receipt. Without Anvil it prints a skip notice and exits successfully.

The read-only example page in `overlays/wei_camavel/example` uses
`Provider.read` for its balance query and is built by the overlay CI job.
