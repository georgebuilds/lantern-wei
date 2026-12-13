---
type: "architecture"
title: "RPC Types and Multicall"
description: "Pure JSON-RPC request values, response codecs, and the Multicall3 applicative."
tags: ["architecture", "rpc", "multicall", "m3"]
status: "stable"
---

# RPC Types and Multicall

`Wei.Rpc`, `Wei.Block`, `Wei.Log`, `Wei.Receipt`, `Wei.Error`, and
`Wei.Multicall` are the pure half of the M3 provider. They do not perform IO,
read the clock, or draw entropy. `wei_eio` moves the encoded bytes, so every
codec is tested from recorded JSON with no network.

## Request values

`Rpc.request` is a GADT whose index is the decoded result type. A request value
carries the method name, the parameter list, and the decoder:

```ocaml
type _ request =
  | Chain_id : Z.t request
  | Balance : { address : Address.t; block : Block.tag } -> U256.t request
  | Call : { call : Call.t; block : Block.tag } -> string request
  | ...
```

`Rpc.encode ~id` produces the JSON-RPC object and `Rpc.decode` consumes the
`result` member. `Rpc.decode_response` checks the id and maps an error object to
`Error.Rpc`, or to `Error.Reverted` when `eth_call` or `eth_estimateGas`
returns revert data that `Abi.decode_revert` recognizes.

Covered methods: `eth_chainId`, `eth_blockNumber`, `eth_getBalance`,
`eth_getTransactionCount`, `eth_gasPrice`, `eth_feeHistory`, `eth_call`,
`eth_estimateGas`, `eth_sendRawTransaction`, `eth_getTransactionByHash`,
`eth_getTransactionReceipt`, `eth_getLogs`, `eth_subscribe`,
`eth_unsubscribe`, `eth_getBlockByNumber`, and `eth_getBlockByHash`.

`Rpc.at_block` replaces the block tag of a state read. It affects only the
requests that have a block parameter; other requests are returned unchanged.

## State reads at a block hash

`Rpc.state_read` is a separate typed family. Use `Rpc.encode_state ~id ~block`
and `Rpc.decode_state_response ~id ~block` for pure JSON-RPC codecs, or
[`Provider.request_state`](provider.md) for Eio dispatch. An explicit
`Rpc.State_block.Tag` sends a named or numbered block as a string. For a hash,
`Rpc.State_block.by_hash hash` sends `{"blockHash":"0x…"}`. Supplying
`~require_canonical:false` or `~require_canonical:true` adds the Boolean
`requireCanonical` field.

| State read | RPC method | Decoded result |
| --- | --- | --- |
| `Read_call` | `eth_call` | Raw DATA bytes, including empty `0x` |
| `Read_balance` | `eth_getBalance` | Minimal QUANTITY in the `U256.t` range |
| `Read_nonce` | `eth_getTransactionCount` | Minimal QUANTITY decoded as `Z.t` |
| `Read_code` | `eth_getCode` | Raw DATA bytes, preserving leading zeros |
| `Read_storage` | `eth_getStorageAt` | Exactly 32 DATA bytes interpreted as big-endian `U256.t` |

Pass the already-derived storage slot as a `U256.t`. Wei sends it as a minimal
quantity between the address and block selector. An unset slot returns a
32-byte zero word. `U256.to_be_bytes` recovers the original word.
A JSON `null` result is a decode error for each of the five reads.

A hash-selected call yields `Error.Reverted` for code 3 with valid revert DATA,
including `0x`. Tag-selected calls use the same classification as legacy
`Rpc.Call`. Other RPC failures preserve the endpoint's code, message and
recognized error data. A missing hash, a noncanonical hash and unavailable
state can yield different errors depending on the node.
[EIP-1898](https://eips.ethereum.org/EIPS/eip-1898)

## Subscriptions

`Wei.Subscription` holds the pure subscription codecs. `kind` is `New_heads` or
`Logs of Log.filter`; a log subscription sends only the address and topic
filters, because it follows the chain rather than a fixed block range.

```ocaml
Rpc.encode ~id:1 (Rpc.Subscribe Subscription.New_heads)
Rpc.encode ~id:2 (Rpc.Unsubscribe subscription_id)
```

`Rpc.Subscribe` decodes the subscription id, which must be a `0x`-prefixed
hexadecimal string. `Rpc.Unsubscribe` decodes the node's boolean
acknowledgement. `Subscription.notification_of_json kind` parses an
`eth_subscription` message and decodes the result as a block header or a log.
The notification keeps the subscription id so a caller can match it to the
connection.

## Errors

`Error.t` keeps five primary cases: transport, JSON-RPC, revert, decode, and
signer. Request argument encoding adds a sixth `Encode` case so that a bad call
value does not masquerade as a response decoding failure.

A transport error carries an endpoint label, never a URL, because RPC URLs
often contain API keys. `Error.is_retryable` is true for timeouts, connection
failures, HTTP 408, 429, and 5xx, and JSON-RPC rate-limit errors. A revert is an
answer, not a transient fault.

## Blocks, logs, and receipts

- `Block.tag` is a closed variant of the five named tags plus a concrete number.
- A block value is a header plus transaction hashes. Full transaction objects
  are not decoded in M3; `eth_getBlockByNumber` and `eth_getBlockByHash` are
  requested with `false`.
- A log carries its block and transaction attribution. A filter models each
  topic position as `Any`, `One`, or `Any_of`; the address list is an OR.
- A receipt keeps the status as `Success`, `Failure`, or `Unknown` so that a
  pre-Byzantium post-state root is not silently treated as success.

Decoders require the standard fields and tolerate unknown ones. That follows
the forward-compatibility rule in the plan: a new node field must not break an
older client.

## Multicall3

`Multicall.t` is an applicative tree. `let+` and `and+` combine calls with
different result types into one `aggregate3` request. A call carries the target,
the ABI witness for its result, the function name and parameters, and a function
that applies the curried ABI encoder:

```ocaml
let+ balance =
  Multicall.call ~target:usdc ~name:"balanceOf" ~returns:Abi.uint256
    Abi.[ address ] (fun encode -> encode owner)
and+ supply =
  Multicall.call ~target:usdc ~name:"totalSupply" ~returns:Abi.uint256
    Abi.[] Fun.id
in
(balance, supply)
```

The `apply` function is necessary because `Abi.encode_call` returns a curried
function whose type is the parameter list's first index. A single existential
argument cannot be applied to that function inside `Multicall`; passing the
continuation keeps the types aligned and lets zero-argument calls use `Fun.id`.

- `aggregate3` is used when no call carries a value.
- `aggregate3Value` is used when any call carries a value; calls without one
  encode zero.
- `outcomes` decodes the raw `(bool, bytes)[]` so a caller can inspect every
  sub-call.
- `decode` returns the first failed or undecodable sub-call as `Call_failed` or
  `Decode`. `allow_failure` defaults to true; it controls whether the
  Multicall3 contract continues after a failure.
- `total_value` sums the values and returns `Value_overflow` instead of raising.

## Limits

The response codecs are strict about shapes and field types, but they do not
take `?limits`, and the JSON parser does not bound nesting depth. The
transports cap a response body at 16 MiB, so a hostile endpoint can still make
a response expensive to parse. Use a trusted endpoint or a proxy limit, or
parse the response with application-level bounds before handing it to these
codecs.

## Testing

`packages/wei/test/fixtures/rpc` holds recorded JSON for a block, receipt, log
array, fee history, and transaction. `test_rpc.ml` checks request encoding,
response decoding, the revert classification, and the block tag codec.
`test_multicall.ml` checks both selectors, `aggregate3` and `aggregate3Value`
encoding, the applicative decode, per-call failure, result counts, and value
overflow.
