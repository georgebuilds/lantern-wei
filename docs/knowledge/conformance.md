---
type: "architecture"
title: "Conformance Fixtures"
description: "Pinned ethereum/tests subsets, skip policy, and gate 1 evidence."
tags: ["testing", "conformance", "ethereum-tests", "release-gate"]
status: "stable"
---

# Conformance Fixtures

Gate 1 requires every conformance fixture to pass or to appear in a skip list
with a reason. The fixtures are vendored files, not a submodule, so a test run
does not need the network and the upstream tree cannot change under us.

## Pinned subsets

| Group | Upstream commit | Runner |
| --- | --- | --- |
| `RLPTests` | `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` | `packages/wei/test/test_rlp.ml` |
| `TransactionTests` | `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` | `packages/wei/test/test_transaction.ml` |
| `ABITests` | `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` | `packages/wei/test/test_abi.ml` |
| `KeyStoreTests` | `f1c999febc70721ad89260ad8f7addd44ed35104` | `packages/wei/test/test_keystore.ml` |

Every group carries the upstream MIT license as `LICENSE`. The vendoring
scripts are `scripts/vendor-rlp-tests.mjs` and
`scripts/vendor-transaction-tests.mjs`.

## Skip list

`packages/wei/test/fixtures/CONFORMANCE.md`
is the authoritative list. It records:

- the seven `TransactionTests` cases that need execution-layer intrinsic-gas
  rules, and the excluded 10 MiB data files;
- the two cases that decode but fail EC recovery, which
  `Transaction.sender` rejects;
- the twenty-one cases that name another network's chain id.

`test_transaction.ml` asserts the counts of each group, so a change in the
pinned fixtures fails the suite. Setting `WEI_CONFORMANCE_REPORT` to a file path
writes the current lists for comparison with the checked-in document.

`RLPTests`, `ABITests`, and `KeyStoreTests` have no skipped fixtures.

## EIP-1898 state reads

The Anvil differential job prints the version and runs a fresh loopback node.
Its pinned-history case verifies independently expected call, balance, nonce,
code and storage values at three canonical blocks. It compares 45 raw results
with the same 45 typed reads and checks 15 unknown-hash failures. The local
run used Anvil 1.10.1 (`7c15a1dd0ca75f2b4d6d7961ac55aacbe5cf6378`).
That version resolves state reads by height and does not enforce
`requireCanonical` in that path. [Anvil hash-to-height resolution](https://github.com/foundry-rs/foundry/blob/7c15a1dd0ca75f2b4d6d7961ac55aacbe5cf6378/crates/anvil/src/eth/backend/mem/mod.rs#L2820-L2846)

The separate Geth experiment in `scripts/conformance/pinned-geth.go`
uses Geth `d8087aba2b926c19ef230de0717b6ddae061b7da` with hash-based archival
state. It inserts two executed siblings at height 1, selects the first and
then the second, and verifies both headers and state roots remain available.
After the switch, all five reads return the first sibling's distinct values
with omitted and false canonicality, and reject it with true. All five
accept true on the new canonical sibling. The versioned transcript includes
both hashes, both roots, by-number resolution and all 25 reads.

Two fresh in-memory runs with Go 1.25.5 produced the same transcript at
`packages/wei_eio/test/fixtures/geth/pinned-state.tsv`.
Regenerate it with `./scripts/conformance/pinned-geth.sh`. The experiment
requires Go and jq, with the public Geth module and its dependencies cached
for an offline rerun. The CI build matrix and oldest-dependencies job run
`./scripts/check-installed-rpc.sh` after installing the OCaml dependencies.
The script uses the committed transcript and an in-process transport to
replay through installed `Provider.request_state` without a network or node.
It checks the legacy exhaustive match and negative pin compile case, and
compiles generated bindings from the installed generator. Run the same
script inside the Wei development switch to reproduce those checks locally.

The pure tests cover exact selector fields, wire order, strict quantities,
raw bytes, storage widths and the pinned call revert policy. The provider
mocks cover reorg, pruning and transport replay. The loopback HTTP tests
distinguish semantic rejection in an accepted body from a non-2xx response
or an oversized 200 response. The fuzz registry includes pinned call and
storage result targets and seeds. Existing accumulated fuzz budget does not
cover these additions.

## Gate status

Gate 1 is met when the conformance tests are green on the release commit and
the skip list above still matches. The suite runs on every supported OCaml
version in the CI matrix for `wei`.

## When CI runs the conformance suite

PRs and main pushes can skip the OCaml matrix and its companion jobs for
edits to existing Markdown concepts directly under `docs/knowledge/` or
the plain-text headline in `landing/index.html`. The headline markup and
decorative period must match. The Knowledge bundle job still runs strict
validation. The index configures that validator, and the fuzzing notes and
release ledger record release evidence. Edits to those three concepts run
the full suite. Pages still deploys landing changes on main.

CI compares the entire PR and the prospective merge against its base, or
the complete before/after range on a push. A new run can replace a run for
the same PR. Each main push has its own run group, so a later prose push
lets an earlier full run finish. Other site edits, installed docs
(including the root README and changelog), package files, workflow edits,
manual runs and unavailable comparisons run the full suite. Release gate
evidence requires a full run on the exact candidate.

The conformance suite also runs on the supported CI platforms.
