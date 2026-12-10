---
type: "process"
title: "Release Gates"
description: "The seven gates from the implementation plan and their current status."
tags: ["release", "quality", "gates"]
status: "draft"
---

# Release Gates

All seven gates from section 10 of the implementation plan must hold before
the `0.1.0` tag, GitHub release, or opam submission. This page records the
evidence and the remaining work. It is updated in the same pull request as the
evidence.

| Gate | Requirement | Status | Evidence or remaining work |
| --- | --- | --- | --- |
| 1 | Every conformance fixture passes, or is in a skip list with a reason | Met | [`conformance.md`](conformance.md) and `packages/wei/test/fixtures/CONFORMANCE.md` |
| 2 | The differential suite agrees with Anvil for types 0, 1, 2, and 4 | Met | [`differential.md`](differential.md) and the `anvil` CI job |
| 3 | Every public decoder accumulates 24 hours of fuzzing without a failure | Not met | 60 s (0.02 h) accumulated by a manual workflow verification on 2026-12-10; the nightly runs continue from that total. See [`fuzzing.md`](fuzzing.md) |
| 4 | Every public value is documented and `odoc` builds without warnings | Met | The documentation pass added comments to every public value; `dune build @doc` passes in CI |
| 5 | The dependency lower bounds build | Pending | The local OCaml 5.2 `wei-lower` switch builds and tests; the `oldest-deps` CI job must also be green on the release commit |
| 6 | An independent reviewer reads signing, RLP, ABI, and SIWE | Not met | No independent review report is recorded yet |
| 7 | `SECURITY.md` states the threat model and the unaudited status | Met | `SECURITY.md` states the threat model, the unaudited status, and the pre-release limits |

Gate 1 and gate 2 are code and fixture work. Gate 3 cannot be shortened: a
nightly run adds at most its own CPU-time budget, and only successful runs add
to the total. Gate 6 needs a person, not a test. Gate 5 needs a clean switch
with the lower bounds pinned and must be green on the release commit.

The release pull request reports the actual accumulated fuzzing time and must
not claim gate 3 before 24 hours. At preparation time the total is 60 seconds
from one manual workflow run. The tag and the opam submission wait for the
coordinator's confirmation that all seven gates hold.

## Release preparation

The shared version is `0.1.0` in `dune-project`. `wei`, `wei_eio`, and
`wei_ppx` use `(= :version)` and release together; `wei_camavel` stays out
until Camavel is in opam. The annotated tag, archive, GitHub release, and opam
submission commands are in `RELEASE.md`. `RELEASE_NOTES.md` holds the
user-facing release notes. No tag or opam submission exists yet.
