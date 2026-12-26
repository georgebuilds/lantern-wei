---
type: "architecture"
title: "WebSocket Client"
description: "The private RFC 6455 client that the subscription watchers use."
tags: ["architecture", "websocket", "eio", "m3b"]
status: "stable"
---

# WebSocket Client

`wei_eio` contains a small RFC 6455 client, `wei_eio_ws`, for the subscription
watchers. It is a private library in the `wei_eio` package, not a public module
and not a separate package. The subscription layer in `Wei_eio.Watch` is its
only caller.

## Why not `httpun-ws-eio`

`httpun-ws-eio` brings a second HTTP stack, and its connection code calls
`Random.int32` for client masks. RFC 6455 requires masks to be unpredictable,
so a deterministic PRNG is the wrong source. The client here uses
`Mirage_crypto_rng.generate` for the 16-byte handshake key and for every
frame mask. `wei_eio` already depended on `mirage-crypto-rng` for TLS, so this
adds no dependency for entropy.

## Handshake

`Ws.connect` sends an HTTP/1.1 `GET` with `Upgrade: websocket`,
`Connection: Upgrade`, `Sec-WebSocket-Key`, and `Sec-WebSocket-Version: 13`.
It accepts only a `101 Switching Protocols` response with a matching
`Sec-WebSocket-Accept`, and reports a rejection with its HTTP status. Extra
request headers are allowed for authentication but a newline is rejected.

## Frames

- Client frames are masked. Server frames must not be masked, and a masked
  server frame is a protocol error.
- Text and binary frames, continuation frames, and interleaved control frames
  are supported. A fragmented message is reassembled before it is returned.
- A ping is answered with a pong before `Ws.recv` returns it.
- A close frame carries a validated code and a UTF-8 reason. A received close
  is returned as `Close`, and `Ws.close` sends the reply.
- Reserved bits, unknown opcodes, a 16-bit length below 126, a 64-bit length at
  or below 65535, a 64-bit length with its high bit set, fragmented control
  frames, and oversized control payloads are rejected.
- Text messages are validated as UTF-8.
- `max_frame_bytes` is checked before the payload is allocated.
  `max_message_bytes` bounds a reassembled message. Both default to 16 MiB, and
  payloads larger than the 64 KiB handshake reader buffer are read in bounded
  chunks so large frames succeed without expanding the handshake limit.

## TLS

`wss://` uses the same TLS setup as `Transport.http`: the system trust anchors
from `ca-certs`, the process CSPRNG installed only when no generator exists,
and `tls-eio`. The shared helpers live in `ws_tls`, which `Transport` also uses.
Both `https://` and `wss://` require a verifiable DNS hostname (`Domain_name.host`)
and reject IP literals or invalid DNS hostnames rather than calling `tls-eio`
without a host name.

## Subscriptions

`Wei_eio.Watch` uses the client for an optional `newHeads` or `logs`
subscription. The private `Ws_subscription` module owns the connection, sends
`eth_subscribe`, matches the subscription id, and calls the watcher's wake
function for each notification. It sends `eth_unsubscribe` and a close frame on
a graceful stop. A dropped connection is retried with exponential backoff and
jitter; the attempt counter persists across premature post-subscribe disconnects
and resets once a subscribed connection has stayed healthy for at least
`max_delay_s`.

The subscription is only a low-latency signal. The polling watcher fetches the
header and `eth_getLogs` range, keeps its parent-hash history, and decides which
logs are canonical. After a reconnect it rewinds to the last seen block and
deduplicates the overlap by block hash and log index. `Removed` always comes
from the polling path.

## Tests

`test_ws.ml` runs against an in-process Eio server that speaks raw RFC 6455.
It covers:

- the opening handshake, a rejected handshake, and a bad accept value;
- masked client frames and unmasked server frames;
- fragmented text and binary messages with an interleaved ping, plus the pong
  reply;
- the close handshake in both directions, with a reason;
- an oversized frame and an oversized reassembled message;
- 32 masks from identical frames, which must not repeat and must not be zero;
- `wss` IP-literal rejection.

`test_subscriptions.ml` runs an in-process fake WebSocket server and a fake
chain. It covers a notification waking the poller, a connection kill with logs
added during the outage, reconnect overlap deduplication, a reorg during the
outage, a failed subscription transport that leaves polling intact, a
`newHeads` wake-up, and `eth_unsubscribe` on a stop.
The reconnect backoff test drives real WebSocket sessions with a controlled
watcher clock. It checks doubling, the configured cap, and the reset after a
healthy session without depending on socket or scheduler latency.

## Extraction decision

The client stays inside `wei_eio` for M3b. The plan's section 12.6 looked for a
second real consumer before extracting a `lantern` package. Camavel's
`Realtime_ws` is a server codec, and sharing it would couple `wei_eio` to a
Camavel package, which the boundaries forbid. The client currently has one
consumer (the watchers) and its tests, so it does not yet meet the cadence,
dependency, audience, and stability criteria in section 12.4.

Revisit extraction when a second independent consumer needs a WebSocket client,
or when the client needs a release while `wei_eio` does not. The extraction
unit is `Ws` together with `Ws_subscription`; the public watcher API would stay
in `wei_eio` until the new package has its own stable release.
