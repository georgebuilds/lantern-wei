# RLP conformance fixtures

These are the `RLPTests` fixtures from
[`ethereum/tests`](https://github.com/ethereum/tests) at commit
`c67e485ff8b5be9abc8ad15345ec21aa22e290d9`:

- `rlptest.json`: valid encodings.
- `invalidRLPTest.json`: encodings that must be rejected.

`packages/wei/test/rlp_fixtures.ml` is generated from them by
`scripts/vendor-rlp-tests.mjs`, followed by `dune fmt`. The generator turns the test format's decimal
integers and `#`-prefixed big integers into minimal big-endian byte strings,
and it leaves the expected encodings as hexadecimal.

The fixtures are MIT licensed; see `LICENSE` in this directory. The upstream
repository contains many more suites than this pinned subset.
