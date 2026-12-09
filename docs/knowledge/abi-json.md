---
type: "architecture"
title: "ABI JSON and Contract Descriptions"
description: "How ABI JSON is bounded, canonicalized, and exposed as contract descriptions."
tags: ["architecture", "abi", "m2"]
status: "stable"
---

# ABI JSON and Contract Descriptions

`Wei.Abi_json` parses the contract ABI array that solc, Foundry, and Hardhat
emit. It is the input to the M4 generator, but it is also useful on its own for
inspecting a contract, computing a selector, or comparing two ABIs.

## What is parsed

| Entry | Fields |
| --- | --- |
| `function` | `name`, `inputs`, `outputs`, `stateMutability` |
| `event` | `name`, `inputs` with `indexed`, `anonymous` |
| `error` | `name`, `inputs` |
| `constructor` | `inputs`, `stateMutability` |
| `fallback` | `stateMutability` |
| `receive` | `stateMutability` |

Unknown fields are ignored. This matters in practice: solc adds
`internalType`, which describes the Solidity source type but not the ABI type,
and other tools add their own annotations. Unknown *entries* are rejected,
because skipping one would silently lose part of the contract.

Legacy ABIs without `stateMutability` are accepted. `payable: true` becomes
`Payable`, `constant: true` becomes `View`, and the default is `Nonpayable`.
`uint` and `int` canonicalize to `uint256` and `int256`.

## Canonicalization

A parameter stores its JSON type, for example `tuple[2][]`, plus its
components. The canonical signature expands the tuple base:

```text
setPair((address,uint256[2]))
batch(uint256[],bytes,bytes32[3])
```

Every base type is validated: integers must be 8 to 256 in steps of 8,
`bytesN` must be 1 to 32, tuple components must be present for a tuple and
absent otherwise, and array lengths cannot be zero, have leading zeroes, or
exceed the limit. A malformed type is reported with a path such as
`entries[0].inputs[1].type`.

## Bounds

The parser checks the input before Yojson allocates a document:

- `max_bytes` (default 1 MiB) bounds the text.
- `max_depth` (default 32) is checked with a small string scan that ignores
  braces and brackets inside strings, so a deeply nested document cannot
  exhaust the stack inside the JSON parser.
- `max_entries` (default 4096) bounds the top-level array.
- `max_params` (default 8192) bounds parameters and tuple components across
  the whole ABI.
- `max_array_length` (default 1,000,000) bounds declared fixed-array lengths.

Each limit is configurable per call. Negative limits raise `Invalid_argument`,
matching the RLP and ABI decoders.

## Fixtures

The independent fixtures in `packages/wei/test/fixtures/abi` cover an ERC-20
contract, a complex contract with constructors, tuples, fixed arrays, overloads,
an anonymous event, fallback, and receive, and malformed variants for an
invalid integer width, a tuple without components, and components on a scalar.
They are original to this repository and use the same MIT license.
