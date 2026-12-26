---
type: "architecture"
title: "Decoder Fuzzing"
description: "The public decoder fuzz harness, its smoke run, and release gate 3."
tags: ["testing", "fuzzing", "release-gate", "nightly"]
status: "stable"
---

# Decoder Fuzzing

Every public string, byte, and JSON decoder is exercised by one mutational
harness in `packages/wei/test/fuzz/`. The
harness has a reproducible seed, a CPU-time budget, a corpus of valid values,
and random JSON generation for the JSON codecs.

## Coverage

The harness registers 65 decoder entries. It covers:

- hex data and quantity, hashes, addresses, U256 and I256 bit strings;
- units and decimal parsing;
- RLP, every ABI witness shape used in the tests, ABI JSON, and revert data;
- transactions, EIP-712 typed data, SIWE messages, signatures, local signers,
  and keystore v3 JSON;
- block tags, block headers and blocks, logs, topics, receipts, and transaction
  objects;
- typed RPC decoding, including the hash-selected call and fixed-width
  storage branches of `Rpc.decode_state_response`;
- subscription notifications, events, calls, and Multicall3 results.

`test/fuzz/fuzz_smoke.ml` runs a one-second CPU-time slice as an ordinary
`dune runtest` case, so a pull request catches a decoder that starts raising.
The nightly Fuzz workflow (`.github/workflows/fuzz.yml`) runs the same
executable with a one-hour budget.

## Accumulating gate 3 time

Gate 3 uses a 24-hour aggregate CPU-time budget from successful runs. The nightly
workflow stores the successful elapsed CPU time in `.fuzz-budget/seconds` and
carries the total across runs with the GitHub Actions cache. A failed run exits
before the total is updated, so it does not count. The workflow also writes the
current total to its step summary and uploads it as an artifact.

The harness samples from a shared decoder registry and measures the process
CPU time for the whole run. Neither the logs nor the budget artifact breaks
time down by decoder. The approved 0.1.0 carry-forward applies to the campaign
total across runs. The [release ledger](release-gates.md) records the split
between the historical and expanded registries and the heads tested.

## Reproducing a failure

The harness prints the failing decoder, the seed, the hexadecimal input, and a
backtrace, then exits nonzero. Re-run with the same seed and a short budget:

```sh
WEI_FUZZ_SEED=<seed> WEI_FUZZ_SECONDS=30 \
  dune exec packages/wei/test/fuzz/fuzz_decoders.exe
```

The deterministic decoders are pure, so the same seed and input reproduce the
same failure without a network or a node.
