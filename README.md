# lantern-wei

`wei` is a standalone Ethereum client library for OCaml backends. It is the first package family under the `lantern` umbrella.

> **Status: planning.** This repository contains the project structure only. The packages build, but they do not export anything yet, and they are not published on opam.

## Packages

| Package | Location | Purpose | Boundary |
| --- | --- | --- | --- |
| `wei` | [`packages/wei`](packages/wei) | Primitives, ABI, transactions, and signing | Pure: it does not perform IO or depend on Eio |
| `wei_eio` | [`packages/wei_eio`](packages/wei_eio) | JSON-RPC transports and provider | Eio only: it does not depend on Lwt |
| `wei_ppx` | [`packages/wei_ppx`](packages/wei_ppx) | Typed contract bindings from ABI JSON or solc artifacts | Build time: it does not perform network IO |
| `wei_camavel` | [`overlays/wei_camavel`](overlays/wei_camavel) | Optional [Camavel](https://github.com/georgebuilds/camavel) integration | The only package that may depend on Camavel |

Dependencies point in one direction: `wei_camavel` uses `wei_eio`, and both `wei_eio` and `wei_ppx` use `wei`. CI enforces these boundaries.

The standalone packages target OCaml 5.2 and later. The overlay targets OCaml 5.5 and later, because Camavel does.

## Development

You need opam, OCaml 5.2 or later, and Dune 3.17 or later.

```sh
dune build @all @install
./scripts/check-package-boundaries.sh
```

The overlay is a separate Dune project. Build the standalone packages first, and then run:

```sh
OCAMLPATH="$PWD/_build/install/default/lib" dune build --root overlays/wei_camavel
```

Design notes are in [`docs/knowledge`](docs/knowledge/index.md).

## License

MIT. See [LICENSE](LICENSE).
