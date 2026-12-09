# ABI corpus

These files are the ABI arrays of published contracts. They are pinned subsets
of the original artifacts, kept as plain ABI JSON so the generator tests the
same input a Dune rule receives.

| File | Source | License |
| --- | --- | --- |
| `erc20.json` | OpenZeppelin Contracts 3.4.2 `IERC20` artifact | MIT |
| `erc721.json` | OpenZeppelin Contracts 3.4.2 `IERC721` artifact | MIT |
| `erc1155.json` | OpenZeppelin Contracts 3.4.2 `IERC1155` artifact | MIT |
| `proxy_admin.json` | OpenZeppelin Contracts 3.4.2 `ProxyAdmin` artifact | MIT |
| `transparent_proxy.json` | OpenZeppelin Contracts 3.4.2 `TransparentUpgradeableProxy` artifact | MIT |
| `uniswap_v3_pool.json` | `@uniswap/v3-core` 1.0.1 `IUniswapV3Pool` artifact | GPL-2.0-or-later |
| `uniswap_v3_router.json` | `@uniswap/v3-periphery` 1.4.4 `SwapRouter` artifact | GPL-2.0-or-later |
| `multicall3.json` | The canonical Multicall3 ABI | MIT |
| `events.json` | Original to this repository | MIT |

The OpenZeppelin and Uniswap files were extracted from the npm tarballs:

```sh
npm pack @openzeppelin/contracts@3.4.2
npm pack @uniswap/v3-core@1.0.1
npm pack @uniswap/v3-periphery@1.4.4
```

Only the `abi` member is retained. The Uniswap files are GPL-2.0-or-later and
are used here as test inputs only; the repository's own code remains MIT.

`events.json` exercises indexed dynamic parameters, an anonymous event,
zero-parameter and one-parameter custom errors, and a multi-parameter event.
