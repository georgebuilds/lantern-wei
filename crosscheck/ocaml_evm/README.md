# ocaml-evm crosscheck

A nightly differential check against
[`reuna-labs/ocaml-evm`](https://github.com/reuna-labs/ocaml-evm), an
independent OCaml Ethereum implementation. It compares the pure parts that both
libraries expose:

- hex data and quantity encoding and decoding;
- EIP-55 address parsing and checksumming;
- U256 conversion and range checks;
- hash parsing and Keccak-256;
- ABI canonical type strings, selectors, encoding, and decoding.

The workflow pins ocaml-evm at commit
`6f1b8cb9fdf9a6737821fd4a8f30c69d6aba0623` and installs it and `wei` in a
dedicated opam switch.

ocaml-evm's transaction and RPC packages are not compared here. Their opam
metadata pins a private fork of mirage-crypto for signing, which is not a
suitable dependency for this repository's cross-library evidence. The release
gates do not depend on this suite; it is additional evidence for the ABI and
primitive layers.

Run it locally after installing both libraries:

```sh
dune build --root crosscheck/ocaml_evm @all
dune exec --root crosscheck/ocaml_evm ./crosscheck.exe
```
