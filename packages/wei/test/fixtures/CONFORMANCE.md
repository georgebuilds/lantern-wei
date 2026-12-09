# Conformance fixtures and skips

The `ethereum/tests` fixtures under this directory are a pinned subset, not a
submodule. The upstream MIT license is copied next to each group, and the
vendoring scripts record the upstream commit:

| Group | Upstream commit | Vendoring script |
| --- | --- | --- |
| `rlptests` | `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` | `scripts/vendor-rlp-tests.mjs` |
| `transactiontests` | `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` | `scripts/vendor-transaction-tests.mjs` |
| `abitests` | `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` | manual copy, with `LICENSE` |
| `keystoretests` | `f1c999febc70721ad89260ad8f7addd44ed35104` | manual copy, with `LICENSE` |

`RLPTests`, `ABITests`, and `KeyStoreTests` have no skipped cases: every
vendored fixture is asserted by `test_rlp.ml`, `test_abi.ml`, or
`test_keystore.ml`.

## TransactionTests skips

`test_transaction.ml` uses the newest fork result that a case provides. Seven
negative fixtures in the pinned subset are skipped because they are rejected by
execution-layer rules that a pure transaction decoder does not implement:

| Case | File | Reason |
| --- | --- | --- |
| `DataTestNotEnoughGAS` | `ttData/DataTestNotEnoughGAS.json` | intrinsic gas is an execution-layer rule |
| `dataTx_bcValidBlockTestFrontier` | `ttData/dataTx_bcValidBlockTestFrontier.json` | intrinsic gas is an execution-layer rule |
| `NotEnoughGasLimit` | `ttGasLimit/NotEnoughGasLimit.json` | intrinsic gas is an execution-layer rule |
| `TransactionWithGasLimitxPriceOverflow` | `ttGasLimit/TransactionWithGasLimitxPriceOverflow.json` | intrinsic cost overflow is an execution-layer rule |
| `TransactionException.GASLIMIT_PRICE_PRODUCT_OVERFLOW` | `ttEIP1559/GasLimitPriceProductOverflow.json` | intrinsic cost overflow is an execution-layer rule |
| `GasLimitPriceProductOverflowPlusOne` | `ttEIP1559/GasLimitPriceProductPlusOneOverflow.json` | intrinsic cost overflow is an execution-layer rule |
| `maxFeePerGas32BytesValue` | `ttEIP1559/maxFeePerGas32BytesValue.json` | intrinsic cost overflow is an execution-layer rule |

The two 10 MiB `ttData/String10MbData*.json` files are excluded when the subset
is vendored. They only exercise an execution-layer data-size limit.

## TransactionTests special handling

These fixtures are not skipped; they pass a different assertion than the
ordinary negative cases.

Two fixtures decode as syntactically valid transactions but fail EC recovery, so
`Transaction.decode` accepts them and `Transaction.sender` rejects them:

- `TransactionWithRvalueHigh` (`ttRSValue`)
- `PointAtInfinity` (`ttSignature`)

Twenty-one fixtures carry `TransactionException.INVALID_CHAINID`. They decode
correctly, but their `v` value names a chain other than the test network's
chain id. The runner accepts any nonzero decoded chain id instead of teaching
the decoder about the test network:

- `RightVRSTestF0000000a` through `RightVRSTestF0000000f` (`ttRSValue`)
- `Vitalik_15`, `Vitalik_16`, `Vitalik_17` (`ttSignature`)
- `V_overflow64bitSigned`, `V_wrongvalue_101`, `V_wrongvalue_121`,
  `V_wrongvalue_122`, `V_wrongvalue_123`, `V_wrongvalue_124`,
  `V_wrongvalue_ff`, `V_wrongvalue_ffff` (`ttVValue`)
- `ValidChainID1InvalidV1` (`ttVValue`)
- `WrongVRSTestVEqual39`, `WrongVRSTestVEqual41` (`ttVValue`)
- `tr201506052141PYTHON` (`ttWrongRLP`)

Regenerating a group with a different upstream commit can change these counts.
`test_transaction.ml` asserts the exact count of each group, so a drift in the
pinned fixtures fails the suite instead of silently changing the coverage.

Set `WEI_CONFORMANCE_REPORT=/path/to/report.txt` when running `test_wei.exe` to
write the current skip and special-handling lists; the checked-in lists above
are the expected report for the pinned commit.
