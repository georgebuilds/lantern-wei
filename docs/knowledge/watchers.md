---
type: "architecture"
title: "Polling and WebSocket Watchers"
description: "Polling watchers with parent-hash reorg detection, optional WebSocket wake-ups, reconnect backfill, and Removed events."
tags: ["architecture", "watchers", "reorg", "websocket", "m3"]
status: "stable"
---

# Polling and WebSocket Watchers

`Wei_eio.Watch` implements the polling foundation for block and log streams.
A WebSocket subscription is an optional optimization: a subscription can drop
events during a reconnect, so every reconnect backfills through the same
polling path. The polling watcher remains the source of truth for canonical
blocks, orphaned logs, and `Removed` events.

## Blocks

```ocaml
Watch.blocks ~sw ~clock ~poll_interval_s ~from ~websocket provider
  (fun header -> ...)
```

Without `from`, the watcher starts at the block after the current head and
reports new headers only. If the initial head lookup fails, the watcher retries
it at the poll interval before emitting any headers instead of falling back to
block zero. With `from`, it walks forward from that number.

The watcher keeps a bounded history of headers. When a new header's
`parent_hash` does not match the previous header, it walks the new chain's
parent links back to a cached block, rewinds `next` to the ancestor plus one,
and emits the replacement headers again. A consumer that needs to react to a
reorg must compare hashes or use `Watch.logs`, which has explicit `Removed`
events. A reorg deeper than `reorg_depth` (default 64) restarts from
`head - reorg_depth`.

## Logs

```ocaml
Watch.logs ~sw ~clock ~reorg_depth ~max_blocks_per_poll ~websocket provider
  filter
  (function
    | Log.Added log -> ...
    | Log.Removed log -> ...)
```

`filter.from_block` selects the start. `None` and `Latest` start at the current
head; `Earliest` starts at zero; `Safe` and `Finalized` resolve the tag to a
number. Only `Earliest` resolves directly to zero: if resolving the initial head
or a `Safe` or `Finalized` start fails, the lookup is retried at the poll
interval rather than falling back to block zero or the current head.
`filter.to_block` is an optional stop; `None` and `Latest` follow the head. For
a `Safe` or `Finalized` stop, a failed tag lookup is retried at the poll
interval before processing logs. A `block_hash` filter is rejected because a
single block is not a stream.

Each poll verifies that the last processed block is still canonical. If it is
not, the watcher finds the highest cached block that is on the new chain,
emits `Removed` for the orphaned logs (newest block first, newest log first),
and re-fetches from the ancestor plus one. If no cached ancestor is found, it
emits `Removed` for every cached log and restarts from `head - reorg_depth`.
That last case is a reorg deeper than the window; the documentation states the
limit instead of pretending to recover it.

`max_blocks_per_poll` (default 100) splits a long backfill into bounded
requests. The watcher fetches a header for each block in the range so a reorg
can be located precisely; the cost is one `eth_getBlockByNumber` per block,
which is bounded by the same limit.

## WebSocket subscriptions

```ocaml
let websocket =
  Watch.websocket ~net ~clock (Uri.of_string "wss://node.example/ws")

Watch.logs ~sw ~clock ~websocket provider filter on_change
```

`Watch.websocket` validates the URI, defaults to the transport's TLS setup for
`wss`, and rejects an IP-literal host for the same certificate reason as HTTPS.
The optional `backoff` record controls `initial_delay_s`, `max_delay_s`, and
`jitter_s`.

`Watch.blocks` subscribes to `newHeads`; `Watch.logs` subscribes to `logs` with
the address and topic filters. A notification wakes the poller via a
non-blocking coalescing wakeup signal so bursts cannot stall WebSocket reads or
ping replies. The subscription payload is not trusted for canonicality: the
poller fetches the header and `eth_getLogs` range, verifies parent-hash
continuity and `log.block_hash` against each fetched header before emitting,
and runs reorg recovery if a fork lands mid-poll. Each WebSocket connection
runs in a per-session switch with a bounded cleanup timeout, and `Watch.logs`
shuts down its subscription switch automatically when a finite `to_block` range
finishes.

A dropped connection reconnects with exponential backoff and deterministic
jitter; the attempt counter persists across premature drops and resets once a
subscribed connection has stayed healthy for at least `max_delay_s`. After a
reconnect, the watcher rewinds its cursor to the last seen
block, re-fetches the log range, and suppresses a change that it already
emitted for the same block hash and log index. `Removed` still comes from the
polling watcher's parent-hash check, not from a node notification. If the
subscription transport cannot connect, the polling watcher continues normally;
the WebSocket fiber keeps retrying in the background until the switch is
cancelled.

## Errors and cancellation

A provider error is retried on the next poll; the watcher does not stop. The
watcher runs in a fiber on `sw`, so cancelling the switch stops it. A WebSocket
transport error only ends the subscription fiber; the polling fiber keeps
running. On a graceful stop the subscriber sends
`eth_unsubscribe` and a close frame before closing the socket.

## Tests

`test_watch.ml` builds a mutable fake chain with `Eio_mock.Backend` and covers:

- normal block delivery;
- a parent-hash reorg that replaces blocks 1 and 2, with the replacement
  headers delivered again;
- a log reorg that emits `Added`, then `Removed` for the orphaned log and
  `Added` for the canonical replacement;
- transient initial head and `Finalized` start or stop lookup failures, which
  retry at the poll interval without replaying history or skipping unfinalized
  ranges.

`test_subscriptions.ml` runs an in-process fake WebSocket server and covers:

- a subscription notification waking the poller before the poll interval;
- a connection kill mid-stream and three logs added during the outage, all
  delivered exactly once after the reconnect;
- a reconnect overlap that is deduplicated to one `Added`;
- a reorg during the outage that emits `Removed` for the orphan and `Added` for
  the replacement;
- polling that keeps working when the subscription transport cannot connect;
- a `newHeads` subscription waking the block watcher;
- `eth_unsubscribe` on a graceful stop;
- exponential reconnect backoff growing across immediate post-subscribe drops
  and resetting after a healthy session.
