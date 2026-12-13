---
type: "architecture"
title: "Signers"
description: "The payload-based signing interface, the local key signer, and the memory-hygiene limits."
tags: ["architecture", "security", "signers", "m5"]
status: "stable"
---

# Signers

`Wei.Signer` is the pure signing boundary. It receives a payload rather than a
digest, because a hardware wallet must display the content and a KMS adapter
can call `Signer.digest` itself. `Wei.Local_signer` is the in-process
implementation over the existing libsecp256k1 binding.

## The payload interface

```ocaml
type payload =
  | Transaction of Transaction.unsigned
  | Message of string
  | Typed_data of Typed_data.dynamic
  | Authorization of Transaction.authorization

type t = {
  address : Address.t;
  sign : payload -> (Signature.t, Error.t) result;
}
```

The record is public so an adapter does not need a monad. A signer that talks
to a remote service, a keystore, or a test double is the same type.

`Signer.digest` is the single source of truth for the payload digest:

| Payload | Digest |
| --- | --- |
| `Transaction` | `Transaction.signing_hash` |
| `Message` | `Message.hash` (EIP-191 version `0x45`) |
| `Typed_data` | `Typed_data.hash_dynamic` (EIP-712) |
| `Authorization` | `Transaction.authorization_hash` |

A transaction or authorization that has no signing hash raises
`Invalid_argument`. `Local_signer.sign` and `Kms.signer` also run
`Transaction.validate_for_signing` before computing a transaction digest,
returning `Error (Error.Signer _)` on signing preflight failures such as a
wrong-chain EIP-7702 authorization; the public `digest` keeps the plan's simple
`payload -> Hash.t` shape.

## Local signer

`Local_signer.of_secret_key`, `of_bytes`, and `of_hex` copy the key into a
Bigarray and derive the address. Signing is deterministic: libsecp256k1 uses
RFC 6979 nonces by default, and no random source is involved in `wei`.

A local signer owns a mutex. `sign` and `dispose` are serialized, so a key is
never read while `dispose` overwrites it. A disposed signer returns
`Error.Signer` instead of signing. The address remains available for
diagnostics, and the printer never prints key bytes.

`Signature.secret_key_to_bytes` is the deliberate export path. It returns a
fresh immutable string, so the caller becomes responsible for its lifetime.

## Keystore v3

`wei.keystore` is a sublibrary with one module, `Wei_keystore.Keystore`. It
implements the Ethereum keystore v3 JSON format: `address`, `ciphertext`,
`cipherparams.iv`, `kdf` and `kdfparams` for scrypt or PBKDF2, `mac`, and
`version`. The optional `Crypto` spelling and an optional `0x` prefix on hex
fields are accepted. Unknown fields are ignored.

The derived key is 32 bytes. The first 16 bytes are the AES-128-CTR key, and
the MAC is `keccak256(derived[16..32] || ciphertext)`. The MAC check uses
`Eqaf.equal`, so a wrong password and a modified ciphertext take the same time
and return the same error. A stored address, when present, must match the
address derived from the decrypted key.

`kdf` supplies scrypt and PBKDF2. `scrypt-kdf` is not used: its mirage-crypto
range predates 1.0. Parsing is bounded by default limits for JSON size and
depth, ciphertext and salt length, scrypt memory (`n * 128 * r`), scrypt
working block (`128 * r * p`), scrypt parallelism, and PBKDF2 iterations. The
second scrypt bound covers the working block, which the KDF allocates
separately from the `n * 128 * r` ROMix memory; both are checked before any KDF
work starts. Unsupported versions, ciphers, KDFs, PRFs, and parameter values
return distinct errors.

Encryption is pure. The caller supplies the IV, the KDF salt, and the optional
id, so the library never draws entropy. Decryption returns a
`Local_signer.t`; the plaintext key lives in its Bigarray and `dispose`
overwrites that buffer. KDF output, AES buffers, and runtime copies remain
best-effort, as described above.

The test fixture is the published `KeyStoreTests` `basic_tests.json` for both
KDFs, pinned at an `ethereum/tests` commit with its MIT license. The tests also
cover a wrong password, a tampered MAC, a tampered ciphertext, a wrong stored
address, unsupported versions and parameters, and scrypt and PBKDF2
encrypt/decrypt round trips.

## KMS helpers

`Wei.Kms` supplies the pure parts of a remote-signer adapter. A KMS signs a
digest and usually returns a DER-encoded ECDSA signature. DER carries `r` and
`s` but no recovery parity, so `Kms.signature_of_der` tries both parities and
keeps the one that recovers the expected address. If the input was high-s, it
normalizes to low-s and flips the parity to match. The result is a
`Signature.t` that `Transaction.sign_with` accepts.

`Kms.signer` wraps a caller-supplied `sign_der` function as a `Signer.t`. For
each payload it calls `Signer.digest`, passes the digest to the KMS, and adapts
the DER result. A transport error is returned unchanged; a DER or address
failure becomes `Error.Signer`. The module deliberately contains no network
client, credential handling, or retry policy. Those belong to the application
or to `wei_eio` after 0.1.

The tests simulate a KMS with an external key: the adapter signs with libsecp256k1
outside the helper, returns DER, and the helper recovers the correct address.
The adapted signature is attached to an EIP-1559 transaction and the recovered
sender is checked. The tests also cover high-s normalization, an invalid DER
input, a signature for another address, and an unchanged transport error.

## Memory hygiene is best effort

The OCaml runtime can copy strings, and libsecp256k1 copies key material into
its own Bigarray for a call. `Local_signer.dispose` therefore overwrites the
one buffer the library controls, but it cannot promise that every copy is
gone. `SECURITY.md` states this plainly. A production deployment with valuable
keys should use a KMS or a hardware wallet and keep only a `Signer.t` in the
process.

## Tests

`packages/wei/test/test_signer.ml` covers:

- digest equality with the EIP-191, EIP-712, transaction, and authorization
  encoders;
- sign and recover round trips for every payload type;
- deterministic signatures that match `Signature.sign`;
- wrong-key rejection and invalid key bytes;
- disposal and the redacted printer.

`packages/wei/test/test_keystore.ml` covers:

- the published `KeyStoreTests` vectors for scrypt and PBKDF2, including the
  stored address in the MyCrypto case and a rewrite through `to_string`;
- a wrong password, a tampered MAC, a tampered ciphertext, and a wrong stored
  address;
- unsupported version, cipher, KDF, PRF, and KDF parameter values;
- scrypt and PBKDF2 encrypt/decrypt round trips and the parser limits.

`packages/wei/test/test_kms.ml` covers:

- DER parsing and recovery for a fresh signature, including the low-s result;
- high-s normalization and parity correction;
- invalid DER and a signature for another address;
- a simulated KMS that signs with an external key, returns DER, recovers the
  expected address, and produces a valid EIP-1559 transaction signature;
- the canonical digest passed to `sign_der` and an unchanged transport error.
