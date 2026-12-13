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
| 3 | Every public decoder accumulates 24 hours of fuzzing without a failure | Not met | Public-release fuzzing resumed with maintainer approval on 2026-12-13. At resumption, 18,060 aggregate CPU-seconds were verified on the historical 63-entry registry, with zero credited campaign seconds on the expanded 65-entry registry. |
| 4 | Every public value is documented and `odoc` builds without warnings | Met | The documentation pass added comments to every public value; `dune build @doc` passes in CI |
| 5 | The dependency lower bounds build | Met | `oldest-deps` CI passed on the M7 pull requests and on the acknowledgement fix in [PR #43](https://github.com/georgebuilds/lantern-wei/pull/43). |
| 6 | An independent reviewer reads signing, RLP, ABI, and SIWE | Pending exact-candidate confirmation | The historical fixes passed a scoped review. The qualification on `f08c6c4` was addressed in PR #43, which passed two independent reviews of the fix. The release coordinator still needs to confirm coverage for the exact release candidate. |
| 7 | `SECURITY.md` states the threat model and the unaudited status | Met | `SECURITY.md` states the threat model, the unaudited status, and the pre-release limits |

## Gate 3 evidence

Six successful historical runs contributed 18,060 aggregate CPU-seconds across
63 entries. The cumulative budget is recorded in artifact `16650334594` from
[run `49048827520`](https://github.com/georgebuilds/lantern-wei/actions/runs/49048827520).
The two entries added in PR #41, `rpc.pinned_call` and `rpc.storage_word`, had
zero credited campaign time when public-release fuzzing resumed. Local and
CI smoke tests are outside the campaign budget. The release coordinator must
verify later credits from successful run artifacts and confirm how historical
time applies to unchanged entries. Even if all historical time carries, the
public gate still requires at least 68,340 more CPU-seconds. See
[`fuzzing.md`](fuzzing.md) for the budget mechanism.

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

These reviews cover the stated commits and changes. Gate 6 remains pending
until the release coordinator explicitly confirms the review coverage of the
exact release candidate. The library remains unaudited.

## Release preparation

The shared version is `0.1.0` in `dune-project`. `wei`, `wei_eio`, and
`wei_ppx` use `(= :version)` and release together; `wei_camavel` stays out
until Camavel is in opam. The annotated tag, archive, GitHub release, and opam
submission commands are in `RELEASE.md`. `RELEASE_NOTES.md` holds the
user-facing release notes. The tag, GitHub release, and opam submission require
all seven gates to hold and separate authorization.
