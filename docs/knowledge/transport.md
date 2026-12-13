---
type: "architecture"
title: "Eio Transports"
description: "HTTP, TLS, fallback, and retry behavior in wei_eio."
tags: ["architecture", "transport", "eio", "m3"]
status: "stable"
---

# Eio Transports

`Wei_eio.Transport` is the only layer that moves bytes. It knows nothing about
JSON-RPC methods, so `wei_eio` tests can replace it with `of_fun` and the
provider remains deterministic.

## Shape

```ocaml
type t
val http :
  net:_ Eio.Net.t -> clock:_ Eio.Time.clock ->
  ?https:https -> ?headers:(string * string) list ->
  ?timeout_s:float -> ?max_response_bytes:int -> ?name:string ->
  Uri.t -> t
val of_fun : name:string -> (string -> (string, Error.transport_reason) result) -> t
val send : t -> string -> (string, Error.transport) result
val fallback : ?rank:bool -> t list -> t
val retry : clock:_ Eio.Time.clock -> ?policy:policy -> t -> t
```

A transport error is `{ endpoint; reason }`. The endpoint is a caller-supplied
label, never a URL, because RPC URLs often contain API keys. The default label
for `http` is the URI host, so the path and query never leak.

`Transport.endpoints` exposes the underlying endpoints. A retry wrapper is
transparent and a fallback is flattened. `Provider.create` uses it to require
that every endpoint reports the same chain id at startup.

## HTTP and TLS

`cohttp-eio` sends one POST per call. Each call uses a scoped switch, so the
connection closes when the response body has been read. `tls-eio` wraps the
socket for `https`, using the system trust anchors from `ca-certs`. The TLS
client is built once per transport; if the trust store cannot be loaded, every
request fails with a TLS error instead of silently falling back to plaintext.
The trust-store and flow helpers live in the private `ws_tls` module, which the
WebSocket client shares, so the two transports cannot drift.

TLS needs a CSPRNG. `Transport.http` checks `Mirage_crypto_rng.default_generator`
and calls `Mirage_crypto_rng_unix.use_default ()` only when none is installed.
An application that already installed its own generator keeps it.

An `https` URI must use a DNS hostname. IP-literal hosts are rejected with
`Invalid_argument` because the current `tls-eio` interface cannot verify an IP
address, so accepting one would skip certificate name validation.

`max_response_bytes` is enforced with `Eio.Buf_read`, which returns
`Buffer_limit_exceeded` before the library allocates an unbounded body. The
default is 16 MiB, matching the ABI decoder's default input bound.

## Retry policy

| Error | Retried |
| --- | --- |
| Timeout, connection failure | yes |
| HTTP 408, 429, 5xx | yes |
| JSON-RPC rate-limit code or message | no; returned to the caller |
| HTTP 4xx other than 408 and 429 | no |
| Revert, decode, encode, signer | no |

`retry` wraps the byte transport, so it cannot see a JSON-RPC error returned in
an HTTP 200 body. `Provider.wait_for_receipt` treats a rate-limit JSON-RPC error
as retryable; other provider requests return it.

The delay for attempt `n` is `min(base * 2^(n-1), max) + jitter`. The jitter is
derived from the endpoint label and attempt number, so a test is reproducible
and two endpoints do not retry in lock step. A finite non-negative numeric
`Retry-After` raises the delay to at least the server's request, bounded by
`max_retry_after_s` (which defaults to the larger of `default_max_retry_after_s`
at 60 s and `policy.max_delay_s`); non-finite values are ignored.

`fallback` tries endpoints in order. A transport error moves to the next
endpoint; a JSON-RPC error is returned immediately. With `rank` enabled, the
next request starts with the endpoint that last succeeded. Ranking uses a
`Stdlib.Atomic` and physical identity of the transport records, so concurrent
requests cannot corrupt the list.

## Testing

`test_transport.ml` covers `of_fun`, fallback order and ranking, an empty
fallback, all-endpoint failure, retry success, non-retryable status, numeric
`Retry-After`, exhausted attempts, invalid policies, and the retryability
predicate. It uses `Eio_mock.Backend` for a deterministic clock.

`test_http.ml` starts a local `cohttp-eio` server and covers a success response,
an HTTP status with `Retry-After`, an oversized response, and a timeout. The
server is a daemon fiber, so its loop is cancelled when the test switch ends.
