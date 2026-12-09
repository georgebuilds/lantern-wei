# wei_ppx

Generate typed OCaml contract bindings, generated event modules and custom
error decoders, and viem-ready TypeScript from contract ABIs.

This package is build-time only. It must not perform network IO or depend on
Eio, Lwt, or Camavel. Its public API is documented with `odoc`; build it with
`dune build @doc`.

## OCaml bindings

```lisp
(rule
 (targets erc20.ml erc20.mli)
 (action
  (run %{exe:../../wei_ppx/bin/wei_bindgen.exe} ocaml
   %{dep:abi/erc20.json} --name erc20 --out-dir .)))
```

The generated file has typed calls:

```ocaml
val balance_of :
  t -> Wei.Address.t -> ([ `View ], Wei.U256.t) Wei.Call.t

val transfer :
  t -> Wei.Address.t -> Wei.U256.t ->
  ([ `Nonpayable ], bool) Wei.Call.t
```

`Provider.read` accepts only view and pure calls; `Wallet.write` accepts only
nonpayable and payable calls; `Wallet.write_payable` requires a payable call
and a value. Misuse does not compile.

The generator accepts a plain ABI array, a Foundry artifact, a Hardhat
artifact, or solc standard JSON. With several contracts in solc standard JSON,
pass `--contract <file>:<name>` or a unique `<name>`.

## Events and errors

Each event becomes a module with a record type, `filter`, and `decode`.
Indexed reference types such as `string`, `bytes`, arrays, and structs are
stored on chain as a hash, so they decode to `Wei.Hash.t`. `decode_error`
returns the contract's generated error type and falls back to
`Unknown of Wei.Error.revert` for standard reverts, unknown selectors, and
malformed payloads.

## TypeScript

```sh
wei-bindgen typescript abi/erc20.json --name erc20 \
  --address 1:0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48 \
  --out erc20.ts --check
```

The output is the ABI as a `const`, so viem infers its types, plus an optional
address map. `--check` exits 1 when the file would change. CI type-checks the
checked-in output against viem.

## Ppx

The `wei_ppx.ppx` sublibrary provides `%wei.contract`:

```lisp
(library
 (name example)
 (libraries wei)
 (preprocess (pps wei_ppx.ppx))
 (preprocessor_deps (file abi/erc20.json)))
```

```ocaml
module Erc20 = [%wei.contract "abi/erc20.json"]
```

The path is relative to the source file. The ppx expands the same source as
the Dune rule into a module expression, so no `.mli` is generated.
