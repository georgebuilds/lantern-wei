---
type: "architecture"
title: "Package Boundaries"
description: "Which packages exist, and which dependencies each one may have."
tags: ["architecture", "packaging"]
status: "stable"
---

# Package Boundaries

| Package | May depend on | Must not depend on |
| --- | --- | --- |
| `wei` | Pure libraries and cryptographic bindings | Unix, Eio, Lwt, Async, HTTP, TLS, Camavel |
| `wei.keystore` | `wei`, `mirage-crypto`, `kdf`, `eqaf`, `zarith`, `yojson` | Unix, Eio, Lwt, Async, HTTP, TLS, Camavel |
| `wei_eio` | `wei`, Eio, HTTP, TLS, URI, Yojson, zarith | Lwt, Async, Camavel |
| `wei_ppx` | `wei`, `yojson`, `zarith`, `cmdliner`, and `ppxlib` for the `wei_ppx.ppx` sublibrary | Unix, Eio, Lwt, Async, HTTP, TLS, Camavel |
| `wei_camavel` | `wei`, `wei_eio`, Camavel | Nothing is forbidden beyond the general rules |

## The keystore sublibrary

`wei.keystore` is a findlib sublibrary of the `wei` opam package, not a
separate package. The `wei` package lists its dependencies so the sublibrary
can build, but the core `wei` library does not link `mirage-crypto`, `kdf`, or
`eqaf`. The module is `Wei_keystore.Keystore`.

## Why the overlay is a separate Dune project

Camavel requires OCaml 5.5 or later, and the standalone packages support OCaml 5.2 or later. If the overlay shared the root Dune project, then installing the dependencies of the root project would also install Camavel and raise the compiler floor for every contributor.

The name is `wei_camavel` rather than `camavel_wei` because the Camavel repository releases every `camavel*` package in lockstep, and this package has its own release cadence.

## Enforcement

- `(implicit_transitive_deps false)` means that a library can only use the dependencies that it lists.
- `scripts/check-package-boundaries.sh` reads the installed `META` files and fails when a package requires a forbidden library.
- The testable libraries declare optional `(instrumentation (backend bisect_ppx_ng))` so CI can measure coverage on OCaml 5.5 and upload Cobertura reports to Codecov without adding `bisect_ppx_ng` or `unix` to the uninstrumented `META` files or `.opam` dependency closures.
