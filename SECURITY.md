# Security policy

`wei` is an Ethereum library for OCaml backends. It signs transactions and
messages, encodes and decodes ABI data and transactions, and handles secret
keys in memory. Mistakes in this code can lose funds, so read this page before
using it with valuable keys.

## Status: unaudited, pre-release

**This library is unaudited and has no published release. Do not use it to
protect production keys or real funds.**

No independent security review has been completed. The library has extensive
unit, property, conformance, differential, and fuzzing tests, but tests are not
a substitute for a review of the signing, RLP, ABI, and SIWE code. The first
`0.1.0` release requires an independent reviewer to read those modules, and it
requires 24 hours of accumulated decoder fuzzing without a failure. Neither
condition has been met at the time of this writing.

The seven release gates and their current evidence are recorded in
`docs/knowledge/release-gates.md`. Until every gate holds, treat every result
as a candidate, not as a guarantee, and run against a testnet first.

## Supported versions

There are no published releases yet. Security fixes are applied to `main`.
Once versions are published, this section will list the supported lines.

## Threat model

### What `wei` protects against

- **Malformed network data.** RLP, ABI, ABI JSON, EIP-712 JSON, transactions,
  signatures, and SIWE messages are checked before allocation or hashing,
  reject non-canonical encodings, and return closed error variants instead of
  raising. A decoder that raises or loops is a bug.
- **Bounded structured decoding.** The RLP, ABI, ABI JSON, EIP-712, SIWE,
  transaction, and keystore decoders accept `?limits` with documented defaults.
  The EIP-712 parser also caps the number of array dimensions at `max_depth`
  and computes each type hash once per document. The RPC, block, log, receipt,
  and subscription response codecs do not accept limits: the transports cap a
  response body at 16 MiB, but the JSON parser does not bound nesting depth, so
  a hostile endpoint can still make a response expensive to parse. Connect
  `wei_eio` only to endpoints you trust to that degree, or put a proxy limit in
  front of them.
- **Signature malleability.** Signing returns low-s signatures as EIP-2
  requires, and transaction decoding rejects high `s`. `Signature.of_bytes`
  accepts a high `s`, because older wallets produced such message signatures
  and EIP-2 applies to transactions; it is documented on the function. A
  caller that uses raw 65-byte signature values as a replay key must normalize
  them or compare the recovered address instead. The recovery parity is
  carried separately from `r` and `s`. Local signing uses RFC 6979
  deterministic nonces through libsecp256k1, so a repeated message cannot
  reuse an ECDSA nonce.
- **Wrong-chain replay.** Legacy transactions sign the chain ID through
  EIP-155, and typed transactions carry the chain ID in the signed payload.
  Callers must still compare it with the node's chain ID.
- **Ambiguous display strings.** Hex data and hex quantities have separate
  decoders. Addresses validate EIP-55 when mixed case is used. SIWE messages
  parse into typed fields rather than being interpreted by substring search.
- **Side-channel timing during scalar multiplication.** libsecp256k1 signs in
  constant time. Each domain owns its signing context, and callers can mix a
  CSPRNG seed into the calling domain's context at startup to enable the
  library's blinding.
- **Oversized inputs.** The structured decoders above have documented default
  limits and accept stricter limits; the RPC response codecs are the exception
  described above. Byte and hex primitives are linear in their input, so bound
  them at the application boundary. The nightly fuzz job exercises the
  decoders.
- **Keystore integrity and wrong passwords.** `wei.keystore` verifies the
  Keccak-256 MAC over the second half of the derived key and the ciphertext in
  constant time before it decrypts anything. It rejects a wrong password, a
  modified ciphertext, an unsupported version, cipher, PRF, or KDF parameter
  set, and a decrypted key whose address does not match the stored address.
  The parser bounds the JSON size, nesting, salt length, ciphertext length,
  scrypt memory (`n * 128 * r` and `128 * r * p`), scrypt parallelization, and
  PBKDF2 iteration count before any KDF work starts.

### What `wei` does not protect against

- **A compromised host.** Malware, a hostile kernel, a debugger, or another
  process with memory access can read keys and signed payloads.
- **A compromised entropy source.** Signing is deterministic (RFC 6979), so a
  bad RNG is not directly involved, but key generation is the caller's job.
  Generate keys with a CSPRNG and keep them outside the library when possible.
- **A malicious node or RPC endpoint.** `wei` is pure and does not talk to a
  node. `wei_eio` checks the chain ID when a provider is created and the
  transports cap a response body at 16 MiB, but the response JSON parser does
  not bound nesting depth, endpoint fallback and reorg handling remain the
  caller's responsibility, and a node can withhold or reorder data. A node
  cannot forge a signature that your key did not produce.
- **A compromised or misconfigured external signer.** `Wei.Kms` checks that a
  DER signature recovers the configured address and normalizes low-s, but it
  does not manage credentials, retries, or the network. The expected address
  comes from configuration, and the remote signer can still refuse, log, or
  leak the digest it receives. A KMS policy is part of the trusted computing
  base.
- **Contract wallets.** `Signature.recover` works for ordinary keys only.
  Safe-style smart accounts require an EIP-1271 call, which is IO and lives in
  `Wei_eio.Eip1271`.
- **User intent.** A valid signature can still authorize a transaction the user
  did not mean to sign. Display and confirmation belong to the application.
- **Side channels outside libsecp256k1.** The OCaml runtime, allocator, and
  hardware are outside the library's control. Blinding is mitigation, not a
  proof.

## Key material

Key erasure is **best effort, not a guarantee**.

- `Signature.secret_key` is an immutable OCaml string. The runtime may copy it
  during garbage collection, move it, or leave stale copies in a young-
  generation heap. `wei` cannot promise that a key is gone after a value is
  dropped.
- `Local_signer` copies the key into a Bigarray and overwrites that buffer on
  `dispose`. Signing temporarily converts the buffer to a string for the
  libsecp256k1 binding and zeroes the temporary buffer afterwards. Copies made
  by the OCaml runtime, the binding, or the caller remain outside the
  library's control. The same applies to the plaintext key that a keystore
  decrypts: it is held in the local signer's Bigarray, but the KDF output,
  AES buffers, and runtime copies are not guaranteed to be erased.
- Keystore encryption needs an IV, a KDF salt, and an optional id. The
  application must generate them with a CSPRNG. A reused IV with the same
  derived key would repeat the AES-CTR keystream, and a weak password or salt
  makes an offline password guess cheaper. Use a strong password and a
  high-entropy salt, or keep valuable keys in a KMS instead of a file.
- Secret keys have redacted printers and no JSON encoders, so they do not leak
  through logs by accident. This does not stop deliberate access.
  `Signature.secret_key_to_bytes` and the keystore export path exist because a
  key must sometimes be handed to another component; treat their results as
  secret and keep their lifetime short.
- For valuable keys, use a hardware wallet or a remote KMS and keep only a
  signing interface in the process. `Signer.t` is designed for that split: a
  KMS adapter can compute `Signer.digest`, sign it externally, and return the
  signature.
- Do not put raw private keys in environment variables or command lines.
  Environment variables leak through process listings and crash reports.

## Reporting a vulnerability

Do not open a public issue for a suspected vulnerability. Report it privately
to the maintainer at `opensource@georgebuilds.com` with:

- the affected version or commit,
- a description of the impact,
- the smallest reproducing input or program, and
- whether the issue is already public.

You will receive an acknowledgement, an assessment, and a coordinated
disclosure plan. Please allow time for a fix and a release before publishing
details.

## Operational guidance

- Run against a testnet first, then a small mainnet value.
- Check the chain ID returned by the node against the chain ID in the
  transaction and the expected configuration.
- Treat ABI JSON, EIP-712 typed data, and SIWE messages from the network as
  untrusted input.
- Set decoder limits appropriate to the application. The defaults are sized
  for ordinary transactions and ABI payloads, not for arbitrary archives.
- Keep dependencies current. The library relies on `zarith`, `digestif`, and
  `secp256k1`, and on the system `libsecp256k1`.
