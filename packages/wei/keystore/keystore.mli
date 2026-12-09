(** Ethereum keystore v3 JSON.

    The keystore format stores a private key encrypted with AES-128-CTR. The
    encryption key comes from scrypt or PBKDF2, and a Keccak-256 MAC over the
    second half of the derived key and the ciphertext detects a wrong password
    or modified data.

    {b This library is pure.} Encryption needs an IV, a KDF salt, and an
    optional id, so they are arguments. The library never draws entropy.
    Decryption returns a {!Wei.Local_signer.t} that holds the plaintext key in a
    Bigarray; key erasure is best effort, as described in the repository
    security policy.

    The parser accepts the fields in the published
    {{:https://github.com/ethereum/tests/tree/develop/KeyStoreTests}KeyStoreTests}
    vectors, including an unprefixed hexadecimal form and the optional [Crypto]
    spelling. Unknown fields are ignored. Supported KDFs are scrypt and PBKDF2
    with HMAC-SHA256. *)

open Wei

(** A pseudorandom function for PBKDF2. *)
type prf = Hmac_sha256

type scrypt = { salt : string; n : int; r : int; p : int; dklen : int }
(** Scrypt parameters. [dklen] must be 32. *)

type pbkdf2 = { salt : string; c : int; dklen : int; prf : prf }
(** PBKDF2 parameters. [dklen] must be 32. *)

(** A key derivation function and its parameters. *)
type kdf = Scrypt of scrypt | Pbkdf2 of pbkdf2

type cipherparams = { iv : string }
(** The AES-128-CTR initialization vector, which is exactly 16 bytes. *)

type crypto = {
  ciphertext : string;
  cipherparams : cipherparams;
  kdf : kdf;
  mac : string;  (** The 32-byte Keccak-256 MAC. *)
}

type t
(** A parsed keystore. Values produced by {!of_string} and {!encrypt} satisfy
    the v3 structural rules. *)

type limits = {
  max_bytes : int;  (** Maximum JSON input size. The default is 1 MiB. *)
  max_depth : int;  (** Maximum JSON nesting. The default is 16. *)
  max_ciphertext : int;
      (** Maximum ciphertext length. The default is 1,024 bytes. *)
  max_salt : int;  (** Maximum salt length. The default is 1,024 bytes. *)
  max_kdf_memory : int;
      (** Maximum scrypt [n * 128 * r] memory, in bytes. The default is 256 MiB.
      *)
  max_scrypt_rp_memory : int;
      (** Maximum scrypt [128 * r * p] working memory, in bytes. The default is
          1 MiB. *)
  max_pbkdf2_iterations : int;
      (** Maximum PBKDF2 iteration count. The default is 10,000,000. *)
  max_scrypt_p : int;  (** Maximum scrypt parallelization. The default is 16. *)
}
(** Parser and KDF work limits. *)

val default_limits : limits
(** The default limits. *)

(** The reason a keystore was rejected. *)
type error =
  | Invalid_json of string  (** Yojson rejected the document. *)
  | Too_large of { field : string; limit : int; actual : int }
  | Too_deep of int  (** The JSON nests deeper than this limit. *)
  | Missing_field of string  (** A required field is absent. *)
  | Wrong_type of { field : string; expected : string }
  | Unsupported_version of int  (** The version is not 3. *)
  | Unsupported_cipher of string  (** The cipher is not [aes-128-ctr]. *)
  | Unsupported_kdf of string  (** The KDF is not scrypt or PBKDF2. *)
  | Unsupported_prf of string  (** The PBKDF2 PRF is not [hmac-sha256]. *)
  | Unsupported_kdf_params of { kdf : string; reason : string }
      (** The KDF parameters are outside the supported ranges. *)
  | Invalid_hex of { field : string; reason : string }
  | Invalid_length of { field : string; expected : int; actual : int }
  | Invalid_parameter of { field : string; reason : string }
  | Wrong_password
      (** The MAC did not match. A modified ciphertext has the same result,
          because the MAC covers the ciphertext and the password. *)
  | Address_mismatch of { expected : Address.t; derived : Address.t }
      (** The decrypted key does not match the stored address. *)
  | Invalid_private_key
      (** The decrypted plaintext is not a 32-byte secp256k1 secret key. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val version : t -> int
(** [version keystore] is the format version, always 3. *)

val id : t -> string option
(** [id keystore] is the optional keystore id. *)

val address : t -> Address.t option
(** [address keystore] is the optional stored address. *)

val crypto : t -> crypto
(** [crypto keystore] is the ciphertext, IV, KDF parameters, and MAC. *)

val kdf_name : kdf -> string
(** [kdf_name kdf] is the JSON name, ["scrypt"] or ["pbkdf2"]. *)

val scrypt_params :
  ?n:int -> ?r:int -> ?p:int -> ?dklen:int -> salt:string -> unit -> kdf
(** [scrypt_params ~salt ()] builds scrypt parameters. Defaults are the geth
    defaults: [n = 262144], [r = 8], [p = 1], and [dklen = 32]. The values are
    checked by {!encrypt}. *)

val pbkdf2_params :
  ?c:int -> ?dklen:int -> ?prf:prf -> salt:string -> unit -> kdf
(** [pbkdf2_params ~salt ()] builds PBKDF2 parameters. Defaults are
    [c = 262144], [dklen = 32], and [prf = Hmac_sha256]. The values are checked
    by {!encrypt}. *)

val of_string : ?limits:limits -> string -> (t, error) result
(** [of_string ?limits text] parses a v3 keystore. [max_bytes] and [max_depth]
    bound the JSON before Yojson allocates a document, and every KDF parameter
    is validated against [limits] before any work starts. Raises
    [Invalid_argument] when a limit is negative. *)

val to_string : t -> string
(** [to_string keystore] is compact JSON with the canonical field order. The
    address, when present, is lowercase without a [0x] prefix. *)

val encrypt :
  ?limits:limits ->
  ?id:string ->
  password:string ->
  kdf:kdf ->
  iv:string ->
  Signature.secret_key ->
  (t, error) result
(** [encrypt ?limits ?id ~password ~kdf ~iv key] derives the encryption key,
    encrypts [key] with AES-128-CTR, and computes the MAC. [iv] must be 16 bytes
    and each KDF parameter is checked against [limits]. [id] is stored verbatim
    when present. The address is derived from [key].

    The caller supplies [iv], the KDF salt, and [id], so the function does not
    draw entropy. Generate them with a CSPRNG at the application boundary. *)

val decrypt : t -> password:string -> (Local_signer.t, error) result
(** [decrypt keystore ~password] checks the MAC in constant time, decrypts the
    ciphertext, validates that it is a 32-byte secret key, and returns a
    {!Wei.Local_signer.t}. A stored address must match the derived address. The
    plaintext key lives in the local signer's Bigarray; call
    {!Wei.Local_signer.dispose} when it is no longer needed.

    A wrong password and a modified ciphertext are indistinguishable and both
    return {!Wrong_password}. *)
