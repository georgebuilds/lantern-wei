---
type: "architecture"
title: "ocaml-evm Crosscheck"
description: "Nightly differential checks against an independent OCaml Ethereum implementation."
tags: ["testing", "crosscheck", "ocaml-evm", "nightly"]
status: "stable"
---

# ocaml-evm Crosscheck

`reuna-labs/ocaml-evm` is an
independent OCaml Ethereum implementation. The nightly
the nightly Crosscheck workflow (`.github/workflows/crosscheck.yml`) installs `wei` and
a pinned ocaml-evm commit in a dedicated opam switch, then runs
`crosscheck/ocaml_evm`.

The suite compares the pure layers that both projects expose:

- hex data and quantity codecs;
- EIP-55 address parsing and checksums;
- U256 range checks and string conversion;
- hash parsing and Keccak-256;
- ABI canonical type strings, selectors, encoding, and decoding.

ocaml-evm's transaction and RPC packages are excluded because their opam
metadata pins a private mirage-crypto fork for signing. That fork is not a
suitable dependency for the release gate's evidence. The release gates do not
depend on this suite; it is additional cross-implementation evidence for the
primitive and ABI layers.

The workflow is pinned to ocaml-evm commit
`6f1b8cb9fdf9a6737821fd4a8f30c69d6aba0623`. Bump the pin deliberately when
ocaml-evm changes its public ABI or primitive APIs.
