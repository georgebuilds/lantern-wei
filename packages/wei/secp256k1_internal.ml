module B = Bigarray.Array1
module S = Secp256k1

let buffer_of_string text =
  let buffer = B.create Bigarray.char Bigarray.c_layout (String.length text) in
  String.iteri (fun index character -> B.set buffer index character) text;
  buffer

let string_of_buffer buffer =
  let length = B.dim buffer in
  let text = Bytes.create length in
  for index = 0 to length - 1 do
    Bytes.set text index (B.get buffer index)
  done;
  Bytes.unsafe_to_string text

(* Each domain owns its signing context. libsecp256k1 does not promise that
   concurrent signing calls may share a context, and [Domain.DLS] guarantees
   that two domains never see the same value. A fresh context is created on the
   first binding call in a domain; it is never shared with another domain.

   Context creation is much more expensive than a sign or verify, but it
   happens once per domain. Cloning a shared base would save that setup; a
   fresh context avoids relying on concurrent const cloning from the shared
   base.

   [default_seed] carries a caller-supplied seed to domains that create their
   context later. [randomize] replaces the calling domain's context
   immediately and records the seed for future domains. It never mutates a
   context that another domain is using, so signing in one domain can overlap
   with randomization in another. A domain that created its context before a
   seed was supplied keeps its unrandomized context; call [randomize] once at
   startup, before spawning signer domains, to seed every domain. *)
let default_seed : string option Atomic.t = Atomic.make None

let create_context () =
  let context = S.Context.create [ S.Context.Verify; S.Context.Sign ] in
  (match Atomic.get default_seed with
  | None -> ()
  | Some seed -> (
      match S.Context.randomize context (buffer_of_string seed) with
      | true -> ()
      | false -> ()
      | exception Invalid_argument _ -> ()));
  context

let domain_context_key = Domain.DLS.new_key create_context
let context () = Domain.DLS.get domain_context_key

let randomize ~seed =
  if String.length seed <> 32 then
    Error "randomization seed must be exactly 32 bytes"
  else
    let fresh = S.Context.create [ S.Context.Verify; S.Context.Sign ] in
    match S.Context.randomize fresh (buffer_of_string seed) with
    | true ->
        Atomic.set default_seed (Some seed);
        Domain.DLS.set domain_context_key fresh;
        Ok ()
    | false -> Error "libsecp256k1 rejected the randomization seed"
    | exception Invalid_argument message -> Error message

let with_binding f =
  try f () with
  | Invalid_argument message -> Error message
  | Failure message -> Error message

let public_key_buffer bytes =
  match String.length bytes with
  | 64 -> "\004" ^ bytes
  | 65 when bytes.[0] = '\004' -> bytes
  | 33 -> bytes
  | _ -> invalid_arg "public key must be 33, 64, or 65 bytes"

let read_public_key bytes =
  let context = context () in
  let key =
    S.Key.read_pk_exn context (buffer_of_string (public_key_buffer bytes))
  in
  let uncompressed = S.Key.to_bytes ~compress:false context key in
  let text = string_of_buffer uncompressed in
  String.sub text 1 64

let sign ~secret_key ~digest =
  with_binding (fun () ->
      let context = context () in
      let key = S.Key.read_sk_exn context (buffer_of_string secret_key) in
      let message = S.Sign.msg_of_bytes_exn (buffer_of_string digest) in
      let signature = S.Sign.sign_recoverable_exn context ~sk:key message in
      let bytes, recovery_id = S.Sign.to_bytes_recid context signature in
      Ok (string_of_buffer bytes, recovery_id))

let verify ~public_key ~digest ~signature =
  try
    let context = context () in
    let key =
      S.Key.read_pk_exn context
        (buffer_of_string (public_key_buffer public_key))
    in
    let message = S.Sign.msg_of_bytes_exn (buffer_of_string digest) in
    let parsed = S.Sign.read_exn context (buffer_of_string signature) in
    S.Sign.verify_exn context ~pk:key ~msg:message ~signature:parsed
  with Invalid_argument _ | Failure _ -> false

let recover ~signature ~recovery_id ~digest =
  with_binding (fun () ->
      let context = context () in
      let parsed =
        S.Sign.read_recoverable_exn context ~recid:recovery_id
          (buffer_of_string signature)
      in
      let message = S.Sign.msg_of_bytes_exn (buffer_of_string digest) in
      let key = S.Sign.recover_exn context ~signature:parsed ~msg:message in
      let uncompressed = S.Key.to_bytes ~compress:false context key in
      let text = string_of_buffer uncompressed in
      Ok (String.sub text 1 64))

let public_key_of_secret secret_key =
  with_binding (fun () ->
      let context = context () in
      let key = S.Key.read_sk_exn context (buffer_of_string secret_key) in
      let public = S.Key.neuterize_exn context key in
      let uncompressed = S.Key.to_bytes ~compress:false context public in
      let text = string_of_buffer uncompressed in
      Ok (String.sub text 1 64))

let secret_key_of_bytes bytes =
  with_binding (fun () ->
      if String.length bytes <> 32 then
        invalid_arg "secret key must be 32 bytes";
      let context = context () in
      ignore (S.Key.read_sk_exn context (buffer_of_string bytes));
      Ok bytes)

let public_key_of_bytes bytes =
  with_binding (fun () -> Ok (read_public_key bytes))
