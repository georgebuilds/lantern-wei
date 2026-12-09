# Transaction test fixtures

These files are a pinned subset of
[`ethereum/tests`](https://github.com/ethereum/tests) `TransactionTests` at
commit `c67e485ff8b5be9abc8ad15345ec21aa22e290d9`, with the upstream MIT
license in `LICENSE`.

The subset covers `ttAddress`, `ttData`, `ttEIP1559`, `ttEIP2930`,
`ttGasLimit`, `ttGasPrice`, `ttNonce`, `ttRSValue`, `ttSignature`,
`ttVValue`, `ttValue`, and `ttWrongRLP`. The two 10 MiB `String10MbData` files
in `ttData` are excluded because they only exercise a data-size limit that
belongs to the execution layer.

Regenerate with:

```sh
node scripts/vendor-transaction-tests.mjs
```

The runner in `test_transaction.ml` uses the newest fork result present for
each case (`Prague`, then `Cancun`, and so on). Valid cases must decode,
re-encode byte-for-byte, hash, and recover the listed sender. Invalid cases
must be rejected, except for two groups that are recorded as skips:

- Seven cases fail only on intrinsic gas or the gas-limit times price product,
  which need execution context.
- Twenty-one `INVALID_CHAINID` cases decode correctly but name a chain other
  than the test network's chain id. The runner requires their chain id to be
  nonzero instead of teaching the decoder about the test network.

Two cases fail only at EC recovery and are rejected by `Transaction.sender`
rather than `Transaction.decode`.

The complete skip list, including the excluded 10 MiB files and the
other-network chain-id cases, is in [../CONFORMANCE.md](../CONFORMANCE.md).
