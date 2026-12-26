---
type: "architecture"
title: "Typed ABI Codec"
description: "How typed witnesses drive ABI encoding, decoding, selectors, events, and reverts."
tags: ["architecture", "abi", "m2"]
status: "stable"
---

# Typed ABI Codec

`Wei.Abi` is the pure ABI layer. It is deliberately separate from the code
generator and ppx in M4: generated code will call these functions, but nothing
here reads files, runs a generator, or depends on time or entropy.

## One witness drives everything

A value of type `'a Abi.ty` is both the description of a Solidity type and the
type of the OCaml value that it encodes. The same value produces the canonical
type string, the function selector, the head/tail encoding, and the decoder.
There is no parallel untyped representation that can drift from the typed one.

A witness is trusted as a type description but validated before use. The
public constructors can build an invalid witness such as `Uint 7` or
`Fixed_bytes 0`, and `encode` and `decode` reject it with `Invalid_bits` or
`Invalid_fixed_bytes` rather than raising. A raw `Record` must have matching
getters and a curried constructor that describe the same fields in the same
order; `record`, `tuple`, and the tuple helpers preserve that invariant.

The scalar mapping follows viem's threshold:

| Solidity | OCaml |
| --- | --- |
| `uint8` to `uint48`, `int8` to `int48` | `int`, range checked |
| wider integers, `uint256`, `int256` | `U256.t` or `I256.t` |
| `address` | `Address.t` |
| `bool` | `bool` |
| `bytes`, `bytesN` | `string`, with `bytesN` length checked |
| `T[]`, `T[k]` | `'a list`, with `T[k]` length checked |
| `struct`, tuple | OCaml record or tuple built with `record` or `tuple` |

`Abi.record` takes a field list, a getter per field, and a curried constructor.
The getters drive encoding and the constructor drives decoding, so an OCaml
record with named fields decodes without a second schema.

## Parameters and curried calls

`('k, 'r) Abi.params` is a list of argument witnesses where `'k` is the curried
OCaml function type of the arguments. `Abi.encode_args` returns that function,
with the result fixed to the encoded string:

```ocaml
let calldata =
  Abi.encode_call ~selector:(Abi.selector "transfer" Abi.[ address; uint256 ])
    Abi.[ address; uint256 ] recipient amount
  |> Result.get_ok
```

The curried encoder returns `(string, error) result`; an invalid runtime value
does not escape as an exception. Argument slots are accumulated in reverse and
copied once into the final encoding.

Argument offsets are relative to the start of the argument block, after the
four-byte selector, which is what EIP-2718 call data expects.

The `[]` and `(::)` constructors are deliberately redefined as `params`
constructors, so `Abi.[ address; uint256 ]` reads as a parameter list. The
cost is that opening `Abi` shadows ordinary list literals in that scope: a
bare `[a; b]` or `x :: rest` builds `params`, not `list`. Use the sugar
deliberately and qualify list code that shares the scope. The sugar stays:
distinct `Nil`/`Cons` constructors would be a breaking change, so that change
is reserved for a later milestone, not this release.

## Strict decoding

- Every integer is range checked against its declared width, and the high bits
  of a `uintN` word must be zero.
- `bool` words must be exactly 0 or 1.
- Address words must have twelve zero high bytes.
- Fixed-bytes values must have zero padding.
- Dynamic offsets must be word-aligned and must point to the next tail, so
  overlapping or out-of-order tails are rejected.
- The input must be consumed exactly; trailing bytes are an error.
- Arrays are bounded by `max_array_length` and by the remaining input before a
  loop starts, so a hostile length cannot force a large allocation or a long
  scan. Aggregates are bounded by `max_depth`.

The default limits are 16 MiB of input, 1,000,000 array elements, and 32 levels
of nesting. All three are configurable per call.

## Decoding a tuple of values

`decode` decodes exactly one ABI value. A function output list, event data, and
a custom-error payload are the tuple of their values without the outer offset
that one dynamic value carries. `decode_tuple` decodes that shape; generated
bindings use it for multi-value outputs, multi-parameter event data, and
multi-field custom errors. The outer offset rule is why a record with a dynamic
field cannot be passed to `decode` when it is a tuple of arguments.

## Events and reverts

- `event_signature` and `event_topic` produce the canonical signature and topic
  zero. `indexed_topic` stores a value type directly as its 32-byte word,
  hashes the raw bytes of `string` and `bytes`, and hashes the in-place padded
  concatenation of elements or members for arrays and structs, matching the
  Solidity ABI specification for indexed parameters.
- `decode_revert` classifies `Error(string)`, `Panic(uint256)`, custom errors,
  and empty data. A standard error with a malformed payload becomes `Custom`
  rather than being discarded.

## Fixtures

The five ABI vectors in `packages/wei/test/fixtures/abitests` are vendored from
`ethereum/tests` at commit `c67e485ff8b5be9abc8ad15345ec21aa22e290d9` with the
upstream MIT license. The test suite also covers type strings, selectors,
events, reverts, strict-decoding failures, and a QCheck round-trip property
over full-width integers, boundary values, arrays, fixed arrays, and tuples.

## Out of scope

- Typed bindings, the TypeScript emitter, and the ppx are M4.
- The provider's revert handling and EIP-1271 verification are later
  milestones. `Abi` only classifies the bytes.
