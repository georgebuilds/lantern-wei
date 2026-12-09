# Test fixtures

`multicall3_runtime.hex` is the deployed runtime bytecode of the canonical
Multicall3 contract at
`0xcA11bde05977b3631167028862bE2a173976CA11`, read from Ethereum mainnet with
`eth_getCode`. Multicall3 is MIT licensed by Michael Elliot and contributors;
the source is <https://github.com/mds1/multicall>.

The Anvil suite uses `anvil_setCode` to install this runtime at the canonical
address so the provider's Multicall3 path can be tested without a deployment.
