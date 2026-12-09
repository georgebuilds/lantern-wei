(** Private wrapper over the [secp256k1] opam binding.

    The binding exchanges keys and signatures as Bigarray buffers. This module
    converts them to and from [string] so that the rest of [wei] never sees the
    binding's types. It is a private module of the library and is not part of
    the public API. *)

val sign : secret_key:string -> digest:string -> (string * int, string) result
(** [sign ~secret_key ~digest] returns a 64-byte compact signature and its
    recovery id. *)

val verify : public_key:string -> digest:string -> signature:string -> bool
(** [verify ~public_key ~digest ~signature] checks a 64-byte compact signature.
*)

val recover :
  signature:string ->
  recovery_id:int ->
  digest:string ->
  (string, string) result
(** [recover ~signature ~recovery_id ~digest] returns a 64-byte public key. *)

val public_key_of_secret : string -> (string, string) result
(** [public_key_of_secret secret_key] returns a 64-byte public key. *)

val secret_key_of_bytes : string -> (string, string) result
(** [secret_key_of_bytes bytes] validates a 32-byte secret key. *)

val public_key_of_bytes : string -> (string, string) result
(** [public_key_of_bytes bytes] validates a 64-byte or 65-byte public key and
    returns the 64-byte form. *)

val randomize : seed:string -> (unit, string) result
(** [randomize ~seed] creates a fresh context for the calling domain, mixes
    [seed] into its blinding value, and installs it for that domain. It also
    records [seed] for domains that create their context later. [seed] must be
    exactly 32 bytes. A context already held by another domain is never mutated.

    Each domain keeps its own context, so concurrent signing never shares a
    libsecp256k1 context. Call [randomize] once at startup before spawning
    signer domains, or once per domain, with output from a CSPRNG. *)
