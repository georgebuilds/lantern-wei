# ABI test fixtures

`basic_abi_tests.json` is vendored from
[`ethereum/tests`](https://github.com/ethereum/tests) at commit
`c67e485ff8b5be9abc8ad15345ec21aa22e290d9`, directory `ABITests`, with its MIT
license in `LICENSE`.

The vectors in `test_abi.ml` cover the same three cases and add the canonical
type strings, selectors, events, reverts, strict-decoding checks, and
round-trip properties. The JSON file is kept so that a later reader can compare
the committed vectors with the upstream source without a network request.
