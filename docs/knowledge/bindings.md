---
type: "architecture"
title: "Typed Bindings, Events, and TypeScript"
description: "The wei-bindgen generator, typed calls, generated events and errors, the TypeScript emitter, and the optional ppx."
tags: ["architecture", "bindings", "code-generation", "m4"]
status: "stable"
---

# Typed Bindings, Events, and TypeScript

`wei_ppx` turns an ABI into typed OCaml and TypeScript. The Dune rule is the
primary front end; the ppx is sugar. Generated OCaml is readable, reviewable,
and ordinary source, so an editor does not need ppx support to work with it.

## Inputs and outputs

`wei-bindgen` accepts four input shapes:

| Input | Shape |
| --- | --- |
| Plain ABI | A JSON array of ABI entries, as in an `abi/*.json` file |
| Foundry artifact | An object with an `abi` array and bytecode |
| Hardhat artifact | An object with `contractName` and an `abi` array |
| solc standard JSON | A `contracts` object of `<file> -> <contract> -> abi` |

A solc standard JSON file with several contracts needs `--contract`, either as
a bare contract name or as `<file>:<name>`. Ambiguous and missing selections
are errors that list the candidates. An artifact whose `abi` member is a JSON
string is accepted, because older Foundry releases wrote it that way.

The `ocaml` subcommand writes `<name>.ml` and `<name>.mli`:

```lisp
(rule
 (targets erc20.ml erc20.mli)
 (action
  (run %{exe:../../wei_ppx/bin/wei_bindgen.exe} ocaml
   %{dep:abi/erc20.json} --name erc20 --out-dir .)))
```

The generator is deterministic: the same ABI and name produce byte-identical
output. `-w -70` is not needed for the generated files because the `.mli`
constrains every exported value.

## Generated shape

```ocaml
type t
val at : Wei.Address.t -> t

val balance_of :
  t -> Wei.Address.t -> ([ `View ], Wei.U256.t) Wei.Call.t

val transfer :
  t -> Wei.Address.t -> Wei.U256.t ->
  ([ `Nonpayable ], bool) Wei.Call.t
```

`Wei.Call.make` stores the target, the Solidity name, the selector, a deferred
calldata encoder, and a return decoder. The mutability index is one of
`` `View ``, `` `Pure ``, `` `Nonpayable ``, or `` `Payable ``.
`Wei_eio.Provider.read` accepts only view and pure calls; `Wei_eio.Wallet.write`
accepts only nonpayable and payable calls; `Wallet.write_payable` accepts only
payable calls. Misuse is a compile error, not a runtime check.

The runtime encoding is deferred so that a curried binding can apply its
arguments before the provider sends the call. A small integer outside its
declared width therefore becomes `Wei.Error.Encode`, not an exception.

`wei` remains pure and does not depend on ppxlib. `Wei.Call`, `Wei.Contract`,
and `Wei.Event` only compute values.

## Types, naming, and unusual ABIs

| Solidity | OCaml |
| --- | --- |
| `uintN` up to 48 bits, `intN` up to 48 bits | `int`, range checked by the encoder |
| wider integers | `Wei.U256.t` or `Wei.I256.t` |
| `address` | `Wei.Address.t` |
| `bytes`, `bytesN` | `string`, with `bytesN` length checked |
| `T[]`, `T[k]` | `'a list`, with `T[k]` length checked |
| `tuple` / struct | a generated record `struct_<path>` |
| `function` | `string`, encoded as `bytes24` |

The 48-bit threshold matches viem, so both sides of an application agree.

- Overloads gain a suffix from the types beyond the common prefix:
  `safe_transfer_from` and `safe_transfer_from_bytes`. A collision is a
  generator error that names the group.
- Function, event, custom-error, and non-empty parameter or component names are
  validated against the Solidity identifier grammar (`[A-Za-z_$][A-Za-z0-9_$]*`)
  before code emission, so malformed identifiers fail generation in both
  `wei-bindgen` and `[%wei.contract]`.
- Valid Solidity identifiers containing `$` map `$` to `_` in OCaml bindings,
  lone `_` maps to `value` or `arg`, and events or errors starting with `_` or
  `$` receive `Event` or `Error` prefixes so generated modules and constructors
  always start with an uppercase ASCII letter.
- OCaml keywords gain a trailing underscore: `to` becomes `to_`, `type`
  becomes `type_`.
- Anonymous parameters become `arg0`, `arg1`, and so on. Duplicate names gain a
  numeric suffix.
- Tuple and fixed-array lengths are checked by the ABI witnesses at encode and
  decode time.
- Function and error selectors and event topics are taken from the canonical
  ABI signature, not from the OCaml type string, so the `function` mapping to
  `bytes24` cannot change a selector.
- A custom-error selector collision is a generator error. An event with too
  many indexed parameters is a generator error; an anonymous event may have
  four, a non-anonymous event three.

Every generated record type is exposed in the `.mli`, because a function
parameter or return value may mention it.

## Events

An event becomes a module with a record type, a filter, and a decoder:

```ocaml
module Transfer : sig
  type t = {
    from : Wei.Address.t;
    to_ : Wei.Address.t;
    value : Wei.U256.t;
  }

  val filter :
    ?from:Wei.Address.t list ->
    ?to_:Wei.Address.t list ->
    unit -> Wei.Log.filter

  val decode : Wei.Log.t -> (t, Wei.Event.error) result
end
```

`filter` builds topic zero and the indexed positions. It does not choose an
address; add one with a record update:
`{ (Transfer.filter ~from:[owner] ()) with address = [token] }`.

`decode` checks topic zero, the topic count, each indexed value, the
non-indexed payload, and every padding byte. Indexed value types decode to
their OCaml type. Indexed reference types such as `string`, `bytes`, arrays,
and structs only exist on chain as a hash, so they decode to `Wei.Hash.t`, and
their filter option is a `Wei.Hash.t list`.

The event data of a multi-parameter event is the tuple of the non-indexed
values without the outer offset of a single dynamic value. `Wei.Event` uses
`Wei.Abi.decode_tuple` for it. The same rule applies to function outputs and
custom-error payloads, so `Wei.Abi.decode_tuple` was added next to `decode`.

## Errors

`decode_error` maps `Wei.Error.revert` to the contract's closed error type:

```ocaml
type error =
  | Insufficient_balance of {
      sender : Wei.Address.t;
      balance : Wei.U256.t;
      needed : Wei.U256.t;
    }
  | Unknown of Wei.Error.revert

val decode_error : Wei.Error.revert -> error
```

A matching selector decodes the payload. `Error(string)`, `Panic(uint256)`,
an unknown selector, and a malformed payload all become `Unknown revert`, so
the original revert data is never lost.

## TypeScript

The `typescript` subcommand emits the ABI as a `const` and an optional address
map:

```ts
// Generated by wei-bindgen from abi/erc20.json. Do not edit.
export const erc20Abi = [/* ... */] as const;
export const erc20Address = {
  1: "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48",
} as const;
```

viem infers `bigint` for `uint256`, `` `0x${string}` `` for addresses, and the
argument tuple for each function. `--check` exits 1 when the file would change,
so CI fails on stale output. `packages/wei_ppx/test/typescript` runs
`tsc --noEmit` against viem; the `typescript` CI job does the same after
`npm ci`. The generated file is checked in, and the `--check` step proves it is
current.

## Ppx sugar

The optional rewriter is the `wei_ppx.ppx` sublibrary:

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

The path is relative to the source file. `(preprocessor_deps)` makes the file
available to the ppx sandbox and makes Dune rebuild when the ABI changes. The
expansion is the same generated source as the Dune rule, parsed into a module
expression. No `.mli` is produced, so the ppx is a convenience for smaller
projects and non-Camavel users; Camavel server packages keep using the Dune
rule because they forbid ppx.

The package name stays `wei_ppx`; `wei_ppx.ppx` is a findlib sublibrary, not a
new opam package.

## Corpus and Anvil

`packages/wei_ppx/test/corpus` generates and compiles bindings for real ABIs in
CI:

- OpenZeppelin 3.4.2 `IERC20`, `IERC721`, `IERC1155`, `ProxyAdmin`, and
  `TransparentUpgradeableProxy` (MIT);
- Uniswap V3 core `IUniswapV3Pool` and periphery `SwapRouter`
  (GPL-2.0-or-later);
- Multicall3 (MIT);
- a small event and error ABI that exercises indexed dynamic values,
  anonymous events, zero-parameter errors, and multi-parameter data.

The fixtures keep their ABI arrays and a provenance note rather than the whole
artifact. The corpus is built by `dune build @all`, not by a special job.

The Anvil differential suite deploys `WeiTestToken`, generated from its ABI,
and covers a balance read, a signed transfer, a log filter and decode, and a
revert decoded into `Insufficient_balance`. The token source and creation
bytecode are committed together.
