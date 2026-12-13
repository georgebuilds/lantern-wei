# wei

The pure Ethereum core for OCaml: primitives, ABI, transactions, messages,
signers, and signing.

M7 adds the documentation pass, the explicit conformance skip list, the
public decoder fuzz harness, and the nightly `ocaml-evm` crosscheck.
The package is still unaudited; see the repository `SECURITY.md`.

M1 provides the primitives: Keccak-256, hex, hashes, EIP-55 addresses, U256 and
I256, units, RLP, and secp256k1 signatures. M2 adds the typed ABI codec,
contract ABI JSON, transaction envelopes through EIP-7702, EIP-191 and EIP-712
message hashing, and EIP-4361 SIWE messages. M3 adds the pure RPC request and
response codecs, Multicall3, and the subscription request and notification
codecs. M4 adds typed calls, events, and generated
bindings. M5 adds the payload-based `Signer` interface, `Local_signer`, the
`wei.keystore` sublibrary, and the `Kms` DER and parity helpers. The package
must not perform IO or depend on Eio, Lwt, or Camavel.

`Wei.Rpc` includes pure EIP-1898 codecs for call, balance, nonce, code and
storage reads selected by block hash or tag. See the
[RPC guide](../../docs/knowledge/rpc.md) for the typed API and result formats.

See the [repository README](../../README.md) for the system libsecp256k1
requirement, the development checks, the conformance skip policy, and the
release gates. The public API is documented with `odoc`; build it with
`dune build @doc`.
