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

## Gate status

Gate 1 is met when the conformance tests are green on the release commit and
the skip list above still matches. The suite runs on every supported OCaml
version in the CI matrix for `wei`.
