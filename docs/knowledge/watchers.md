---
type: "architecture"
title: "Polling Watchers"
description: "Block and log polling with parent-hash reorg detection and Removed events."
tags: ["architecture", "watchers", "reorg", "m3"]
status: "stable"
---

# Polling Watchers

`Wei_eio.Watch` implements the polling foundation for subscriptions. WebSocket
is deferred to M3b: a WebSocket subscription can drop events during a
reconnect, so a correct consumer needs an `eth_getLogs` backfill anyway.

## Blocks

```ocaml
Watch.blocks ~sw ~clock ~poll_interval_s ~from provider (fun header -> ...)
```

Without `from`, the watcher starts at the block after the current head and
reports new headers only. With `from`, it walks forward from that number.

The watcher keeps a bounded history of headers. When a new header's
`parent_hash` does not match the previous header, it walks the new chain's
parent links back to a cached block, rewinds `next` to the ancestor plus one,
and emits the replacement headers again. A consumer that needs to react to a
reorg must compare hashes or use `Watch.logs`, which has explicit `Removed`
events. A reorg deeper than `reorg_depth` (default 64) restarts from
`head - reorg_depth`.

## Logs

```ocaml
Watch.logs ~sw ~clock ~reorg_depth ~max_blocks_per_poll provider filter
  (function
    | Log.Added log -> ...
    | Log.Removed log -> ...)
```

`filter.from_block` selects the start. `None` and `Latest` start at the current
head; `Earliest` starts at zero; `Safe` and `Finalized` resolve the tag to a
number. `filter.to_block` is an optional stop; `None` and `Latest` follow the
head. A `block_hash` filter is rejected because a single block is not a stream.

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

## Errors and cancellation

A provider error is retried on the next poll; the watcher does not stop. The
watcher runs in a fiber on `sw`, so cancelling the switch stops it. A
`Receipt_timeout`-like separate stop condition is not needed: the switch is the
lifetime.

## Tests

`test_watch.ml` builds a mutable fake chain and covers:

- normal block delivery;
- a parent-hash reorg that replaces blocks 1 and 2, with the replacement
  headers delivered again;
- a log reorg that emits `Added`, then `Removed` for the orphaned log and
  `Added` for the canonical replacement.

The tests use `Eio_mock.Backend` so the poll clock is deterministic.
