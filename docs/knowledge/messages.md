---
type: "architecture"
title: "EIP-191 and EIP-712 Messages"
description: "Personal signing, typed structured data, and the dynamic typed-data JSON form."
tags: ["architecture", "messages", "eip712", "m2"]
status: "stable"
---

# EIP-191 and EIP-712 Messages

## EIP-191 personal signing

`Wei.Message` implements version `0x45`:

```text
"\x19Ethereum Signed Message:\n" || decimal byte length || message
```

The digest is Keccak-256 of that payload, and recovery is the ordinary
secp256k1 recovery from M1. The length is bytes, not characters, so a UTF-8
message hashes over its encoded bytes. `prefixed_message` exposes the exact
payload for debugging and for SIWE, which hashes the same encoding.

## EIP-712 typed data

The digest is:

```text
keccak256("\x19\x01" || domainSeparator || hashStruct(message))
```

`hashStruct(value) = keccak256(typeHash || encodeData(value))`, where
`typeHash = keccak256(encodeType(type))`.

### Typed API

The typed form reuses `Abi.Record` descriptors:

```ocaml
let descriptor = Typed_data.of_abi mail_ty |> Result.get_ok in
let digest = Typed_data.hash domain descriptor mail |> Result.get_ok
```

`Typed_data.hash` and `hash_struct` return results so a field value that does
not fit its descriptor is reported rather than raised.

The record name is the EIP-712 struct name, the field names are the member
names, and the field witnesses produce the member types. Nested records keep
their own names. Tuples are rejected because EIP-712 has no tuple type.

The domain is a record of optional fields. Only the present fields appear in
the `EIP712Domain` type, in the canonical order `name`, `version`, `chainId`,
`verifyingContract`, `salt`.

### Dynamic API

`Typed_data.of_string` parses the `eth_signTypedData_v4` JSON envelope:
`types`, `primaryType`, `domain`, and `message`. It validates every declared
field, rejects unknown types, invalid identifiers, integer overflow, wrong
fixed-array lengths, and cyclic type graphs, ignores unknown fields, and
computes the digest. The dynamic form exists because a wallet or a browser
sends JSON; the typed form exists because generated bindings know their types.

`encodeType` emits the primary type first, then every referenced struct in
alphabetical order. This is the rule that the EIP-712 example and ethers
follow; sorting every name including the primary would produce a different
type hash whenever a dependency sorts before the primary.

### Encoding rules

| Type | EIP-712 encoding |
| --- | --- |
| `address` | 12 zero bytes then 20 address bytes |
| `bool` | 32-byte 0 or 1 |
| `uintN`, `intN` | 32-byte two's complement, range checked |
| `bytesN` | right-padded to 32 bytes, length checked |
| `bytes`, `string` | Keccak-256 of the contents |
| `T[]`, `T[k]` | Keccak-256 of the concatenated 32-byte element encodings |
| struct | its `hashStruct`, a 32-byte hash |

Arrays nest: an element that is itself an array contributes its own 32-byte
hash, so `uint16[2][]` is a hash of two element hashes.

## Limits

The dynamic parser bounds the input before Yojson allocates: 1 MiB of text, 256
types, 4,096 total fields, 100,000 array elements, and 32 levels of nesting.
`max_depth` also bounds array and struct nesting after parsing, and a type with
more than `max_depth` array dimensions is rejected. The parser indexes type names
and resolves custom fields to definition indices. It checks the complete type graph once, then computes
and caches each type hash when a value needs it. Dependency traversal visits
each reachable definition once per hash. Each value object is scanned once against its schema field index. Encoding
uses the first occurrence of each declared field in schema order. Both `of_json` and `of_string` enforce the struct depth limit. Every limit is configurable. Negative limits
raise `Invalid_argument`. The typed API trusts descriptors constructed by
application code and therefore has no configurable limits; the values are
already typed and finite, and it caches each record's type hash for the
duration of one `hash` or `hash_struct` call.

## Vectors

- EIP-191 hashes and signatures for empty, ASCII, and UTF-8 messages from
  ethers 6.17.0.
- The EIP-712 `Mail` example: domain separator
  `0xf2cee375...12090f`, message hash `0xc52c0ee5...4b371e`, and digest
  `0xbe609aee...957bd2`, checked through both the typed and dynamic APIs.
- A complex vector with nested structs, arrays of structs, a two-dimensional
  array, `bytes8`, `int256`, and a domain salt, checked against ethers.

## Out of scope

- Recovering a smart-account signer through EIP-1271, which needs IO.
- Counterfactual wallet signatures (EIP-6492).
- Signer integration and session storage, which belong to M5 and M6.
