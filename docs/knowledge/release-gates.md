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
evidence and the remaining work.

| Gate | Requirement | Status | Evidence or remaining work |
| --- | --- | --- | --- |
| 1 | Every conformance fixture passes, or is in a skip list with a reason | Met | [`conformance.md`](conformance.md) and `packages/wei/test/fixtures/CONFORMANCE.md` |
| 2 | The differential suite agrees with Anvil for types 0, 1, 2, and 4 | Met | [`differential.md`](differential.md) and the `anvil` CI job |
| 3 | 24 hours of successful aggregate decoder fuzzing | Met with approved carry-forward | The campaign crossed 86,400 CPU-seconds on 2026-12-19 UTC. The verified threshold artifact records 86,460 seconds, including 18,060 historical seconds on the 63-entry registry. |
| 4 | Every public value is documented and `odoc` builds without warnings | Met | The documentation pass added comments to every public value; `dune build @doc` passes in CI |
| 5 | The dependency lower bounds build | Met | `oldest-deps` CI passed on the M7 pull requests and on the acknowledgement fix in [PR #43](https://github.com/georgebuilds/lantern-wei/pull/43). |
| 6 | An independent reviewer reads signing, RLP, ABI, and SIWE | Passed on the engineering base | Independent review passed on `5231d303`. The next two merges changed only landing files. The release preparation delta requires its own targeted review and green CI before tagging. |
| 7 | `SECURITY.md` states the threat model and the unaudited status | Met | `SECURITY.md` states the threat model, the unaudited status, and the pre-release limits |

## Gate 3 evidence

Six successful historical runs contributed 18,060 aggregate CPU-seconds across
63 entries. The cumulative budget is recorded in artifact `16650334594` from
[run `49048827520`](https://github.com/georgebuilds/lantern-wei/actions/runs/49048827520).
PR #41 added `rpc.pinned_call` and `rpc.storage_word`. These two entries first
ran in the resumed campaign. The maintainer approved counting the historical
time toward the 86,400-second aggregate threshold.

| Successful run | Head | Entries | Seed | CPU-seconds | Iterations | Budget artifact and cumulative CPU-seconds |
| --- | --- | ---: | ---: | ---: | ---: | --- |
| [First resumed nightly](https://github.com/georgebuilds/lantern-wei/actions/runs/49205778600) | `d4b9f68` | 65 | 7 | 3,600 | 2,511,927,526 | [16717299125](https://github.com/georgebuilds/lantern-wei/actions/runs/49205778600/artifacts/16717299125) · 21,660 |
| [Threshold run](https://github.com/georgebuilds/lantern-wei/actions/runs/50407270532) | `03fe1a23` | 65 | 25 | 3,600 | 1,944,496,395 | [17279002730](https://github.com/georgebuilds/lantern-wei/actions/runs/50407270532/artifacts/17279002730) · 86,460 |
| [2026-12-19 nightly](https://github.com/georgebuilds/lantern-wei/actions/runs/50436990435) | `03fe1a23` | 65 | 26 | 3,600 | 1,959,615,925 | [17290084996](https://github.com/georgebuilds/lantern-wei/actions/runs/50436990435/artifacts/17290084996) · 90,060 |

The threshold total was 18,060 historical CPU-seconds plus 68,400 on the
65-entry registry. The later nightly brought the latter to 72,000. That
snapshot spans 3,600 seconds on `d4b9f68`, 25,200 on `5231d303`, 3,600 on
`101fb1e4`, and 39,600 on `03fe1a23`. PR #51 refreshed the landing site
between `d4b9f68` and `5231d303`. PRs #53 and #54 also landed in that
interval and changed package code, including decoder implementations.
The fuzz registry and workflow stayed the same.

The harness measures process CPU time for the whole run and reports one
aggregate and one iteration count. The budget therefore represents multiple
heads and shared time across the registry. It provides no per-decoder timing
or individual timing for the added or changed decoders. Local and CI smoke
tests are outside the campaign budget. See [`fuzzing.md`](fuzzing.md).

The separate private read-only pilot remains paused. Its offline chain ID and
block height checks passed at `804be953c5b91b59ef8b89800594d135dbc4fbfd`, and
its historical total was 18,060 of the separate 21,600-second threshold.
Resuming that pilot requires separate authorization.

## Gate 6 review history

The initial independent review failed with five confirmed findings:

- **F1, release blocker:** an EIP-1271 selector and return-value bug in
  `wei_eio`.
- **F2:** a SIWE nonce replay in the Camavel overlay.
- **F3:** superlinear EIP-712 encoding.
- **F4:** the keystore scrypt memory bound ignores `p`.
- **F5:** overstated claims in `SECURITY.md`.

The intermediate re-review still failed on F3 and confirmed closure of F1,
F2, F4, and F5. The SIWE fix merged in
[PR #34](https://github.com/georgebuilds/lantern-wei/pull/34) at `25ee7ad`.
After the EIP-712 follow-up, independent source and CI review passed on PR #33
head `ea0d1c99253bc99f28e3768723c415c1a6f5a96c`. The squash
`c34a52e7fe8cd46d772d7489b10a05b78f79388c` has the identical reviewed tree.
[PR #33](https://github.com/georgebuilds/lantern-wei/pull/33)

The independent candidate review of `f08c6c464f0191e4b9db5209ecd21122d2c4bc88`
was qualified. It confirmed the F1–F5 fixes carried forward and found that a
raw submission rejection could be misclassified as a duplicate
acknowledgement and advance the wallet nonce cache. PR #43 tightened the
match and added provider and wallet regressions. Two independent reviews
approved head `9bde5c5e59774a93c086e25125de0839e12a2561`. It merged as
`2c4ee8b6052dded08d4af2da5e3be82127a221b0` with the identical reviewed tree
`1bcd0b7bb559e6b85747ce35314ca6e5d225cf13`.
[PR #43](https://github.com/georgebuilds/lantern-wei/pull/43)

The independent final engineering review passed on
`5231d303fec343b79be207cefdacddde46ace0e6` (tree
`b78d3a4b01c619aa3477563f2a90ac153ad50107`). It covered the changes from
`865fb80` through PRs #50, #51, #53, and #54 and confirmed the historical
fixes and acknowledgement fix carried forward. The exact base passed all 15
[CI jobs](https://github.com/georgebuilds/lantern-wei/actions/runs/49409177861)
and all 96
[ocaml-evm crosschecks](https://github.com/georgebuilds/lantern-wei/actions/runs/49466297843).
The library remains unaudited.

PRs #52 and #56 advanced `main` to
`03fe1a2355e1517d56f22e9b89b9b35f26781368` by changing only
`landing/index.html`, `landing/llms.txt`, and `landing/wei.css`. The
`packages/`, `overlays/`, and `dune-project` trees matched the reviewed base.
The two landing-only pushes failed the same OCaml 5.4 macOS reconnect test
that compared wall-clock intervals between server replies. The release
preparation changes include a deterministic test for the backoff policy.
Review that delta and require fresh green CI, including macOS, before tagging.

## Release preparation

The shared version is `0.1.0` in `dune-project`. `wei`, `wei_eio`, and
`wei_ppx` use `(= :version)` and release together. The optional `wei_camavel`
overlay stays out of package publication. The maintainer authorized the
release docs, annotated `0.1.0` tag, and GitHub Release once verification is
complete. Opam submission is on hold. See `RELEASE.md` for the procedure and
`RELEASE_NOTES.md` for the release notes.
