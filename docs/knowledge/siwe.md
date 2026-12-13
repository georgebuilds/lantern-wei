---
type: "architecture"
title: "SIWE Messages"
description: "EIP-4361 formatting, parsing, hashing, and verification helpers."
tags: ["architecture", "siwe", "eip4361", "m2"]
status: "stable"
---

# SIWE Messages

`Wei.Siwe` implements the EIP-4361 message format. It is a pure value layer:
it formats, parses, hashes, signs, and verifies a message. Session state,
nonce storage, clocks, domain checks, and HTTP belong to the Camavel overlay in
M6.

## Strictness is the point

The signature covers the exact message text. A parser that normalizes case,
whitespace, or line endings would verify a different message than the user
saw, so parsing is strict:

- one `LF` between lines, no `CR`;
- the first line ends with ` wants you to sign in with your Ethereum account:`;
- the address is the EIP-55 checksummed form;
- the blank-line shape is exact: with no statement there are two blank lines
  between the address and `URI`, and with a statement there is one blank line
  before and after it;
- `Version: 1` is required;
- the chain ID is decimal with no leading zeroes and is positive;
- the nonce is at least eight alphanumeric characters;
- timestamps are RFC 3339 with an uppercase `T` and `Z`, checked for calendar
  validity including leap years;
- URIs are absolute, and request IDs contain no spaces or controls;
- optional fields appear in the EIP-4361 order and only once; a duplicate is
  reported as `Duplicate_field`, and a new field before an earlier one as
  `Out_of_order`;
- a trailing newline is an error, because it would change the digest.

Formatting always emits the canonical text, and a parsed message round-trips
byte-for-byte.

## API

- `make` validates and builds a message from parts. Timestamps are kept exactly
  as supplied after validation, so the signed text is predictable.
- `parse` returns a typed message or a closed error.
- `to_string` is the exact EIP-4361 text.
- `hash` is the EIP-191 digest of that text. `sign` signs it and `verify`
  checks that the signature recovers to the message address.
- `valid_nonce` is a helper for the session layer's nonce generator.
- Accessors expose every field without letting callers mutate a message.

## Parser structure

`Siwe.parse_fields` is a mutable phase machine: a state ref for the required
fields, `last_optional` and a bit set for optional order and uniqueness, and
field refs that accumulate values. It is correct and fully tested, but a
recursive-descent parser that carries the phase and accumulated fields as
parameters would be easier to audit. It is a cleanup candidate for a later
change if the independent review keeps recommending it; this release does not
rewrite it.

## Reference vector

The canonical example from EIP-4361 (`service.org`, chain 1, nonce
`32891756`, issued at `2021-09-30T16:25:24Z`, two resources) parses,
round-trips, and hashes to
`0x490d2a83c739dc9b701942eff5a29d8dff2fc7ae065f471683141702708041d3`.
The test also covers a scheme, no statement, every optional field, signature
verification, wrong signers, and each malformed shape.

## Out of scope

- Storing and consuming nonces, and checking the time window against a clock.
  `Wei_eio.Siwe` checks a message against an explicitly supplied expectation,
  and `Wei_camavel.Siwe` owns the session nonce, the required atomic
  `claim_nonce` callback, and the clock. The pure core has no nonce store.
- Comparing the domain, scheme, URI, or chain ID with server configuration in
  the pure core. `Wei_eio.Siwe` performs those checks, deriving the expected
  scheme from the expected URI and defaulting an omitted scheme to `https`.
- EIP-1271 smart-account verification. `Wei_eio.Eip1271` makes the provider
  call; `Wei_camavel.Siwe` uses it after recovery fails.
- Session creation, CSRF protection, and rate limits: these belong to Camavel
  and `wei_camavel`.
