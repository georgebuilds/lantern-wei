---
type: "architecture"
title: "Pre-M2 Hardening"
description: "Limits, property-test reproducibility, context randomization, and fuzzing added before M2."
tags: ["architecture", "security", "testing", "m2"]
status: "stable"
---

# Pre-M2 Hardening

The M1 re-review found four gaps that did not justify reopening M1 but had to
be closed before the ABI and transaction layers started relying on them:
decoder limits, reproducible properties, context randomization, and fuzzing.
This change also adds the security policy and fixes the clean-switch CI job.

## Decoder limits

`Rlp.default_limits.max_items` is now 65,536 rather than 4,096. The top-level
value counts as one item, so the old limit rejected a 4,096-element list, which
is the shape of a large EIP-2930 access list. The limit remains configurable,
and a test pins the default. `max_size` stays at 16 MiB and `max_depth` at 32.

M2 decoders pass their own stricter limits where the format is known, so the
default only applies to callers that decode arbitrary RLP.

## Reproducible properties

Every QCheck property prints its seed and accepts `WEI_QCHECK_SEED` as an
override. Failure messages repeat the seed, so a CI log is enough to replay a
counterexample locally. Generators include full-width values and the boundary
cases that uniform 256-bit draws almost never reach: zero, one, the maximum,
and values around `2^128` and `2^255`. The U256 property covers checked
`div`, `rem`, and both `mul_div` rounding modes, including overflow.

## Context randomization

`Signature.randomize ~seed` clones the unrandomized base context, mixes the
32-byte seed into the clone's blinding value, and atomically replaces the
shared context. A context that another domain is already using is never
mutated, so signing can proceed during the swap. The multi-domain test signs
from four domains while one of them performs repeated swaps.

The base context is created eagerly, so no domain races a lazy initialization.
The seed must come from a CSPRNG; the function does not draw entropy itself
because `wei` is pure.

## Fuzzing

`packages/wei/test/fuzz/fuzz_decoders.ml` is a mutational fuzzer for the public
decoders. It takes `WEI_FUZZ_SEED` and a CPU-time budget from
`WEI_FUZZ_SECONDS`, prints both, and fails on an exception or on an RLP input
that decodes but does not re-encode canonically. The nightly workflow runs it
for 300 seconds. M2 added the ABI, ABI JSON, transaction, EIP-712, and SIWE
decoders to the same list.

This is a smoke fuzzer. It complements the properties and conformance fixtures
and does not replace coverage-guided fuzzing or an audit.

## Security policy

`SECURITY.md` at the repository root states that the library is unaudited, on
which threats it focuses, which it leaves to the runtime and the application,
and why key erasure is best effort: secret keys are immutable OCaml strings
that the runtime may copy. Valuable keys should live in a hardware wallet or a
KMS.

## Clean-switch closure

The closure job installs `./wei.opam` rather than the whole workspace. The
whole-workspace command would build the placeholder `wei_eio` package once it
gains Eio in M3, so the check would fail for an unrelated reason.
