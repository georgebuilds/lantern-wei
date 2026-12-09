(** Ethereum transaction envelopes.

    Unsigned and signed transactions are different types, so an unsigned value
    cannot be submitted and a signed value cannot be modified without keeping
    its signature consistent. {!sign_with} is the only way to attach a
    signature, and it rejects a high [s].

    Supported envelopes:

    - legacy, with or without an EIP-155 chain id;
    - EIP-2930 access-list transactions;
    - EIP-1559 fee-market transactions;
    - EIP-4844 blob transactions, **envelope only**: the versioned hashes are
      carried, but blobs, commitments, proofs, and KZG are out of scope;
    - EIP-7702 authorizations and type-4 envelopes.

    Decoding rejects non-canonical RLP integers, wrong field counts, invalid
    addresses, bad [v] or y-parity values, high [s], unknown type bytes, and
    type-specific obligations such as a missing destination or an empty
    authorization list. It does not recover the sender; use {!sender}. *)

type access = { address : Address.t; storage_keys : Hash.t list }
(** One EIP-2930 access-list entry. *)

type authorization = {
  chain_id : U256.t;  (** Zero means valid on every chain. *)
  address : Address.t;
  nonce : U256.t;
  signature : Signature.t;
}
(** One EIP-7702 authorization. The signature is over the authorization hash and
    must be low-s. *)

type legacy = {
  chain_id : U256.t option;
  nonce : U256.t;
  gas_price : U256.t;
  gas : U256.t;
  to_ : Address.t option;  (** [None] creates a contract. *)
  value : U256.t;
  data : string;
}
(** A legacy transaction. [chain_id = None] is pre-EIP-155; [Some chain_id]
    signs the EIP-155 payload and encodes [v = chain_id * 2 + 35 + parity]. *)

type eip2930 = {
  chain_id : U256.t;
  nonce : U256.t;
  gas_price : U256.t;
  gas : U256.t;
  to_ : Address.t option;
  value : U256.t;
  data : string;
  access_list : access list;
}
(** An EIP-2930 transaction. *)

type eip1559 = {
  chain_id : U256.t;
  nonce : U256.t;
  max_priority_fee_per_gas : U256.t;
  max_fee_per_gas : U256.t;
  gas : U256.t;
  to_ : Address.t option;
  value : U256.t;
  data : string;
  access_list : access list;
}
(** An EIP-1559 transaction. *)

type eip4844 = {
  chain_id : U256.t;
  nonce : U256.t;
  max_priority_fee_per_gas : U256.t;
  max_fee_per_gas : U256.t;
  gas : U256.t;
  to_ : Address.t;
  value : U256.t;
  data : string;
  access_list : access list;
  max_fee_per_blob_gas : U256.t;
  blob_versioned_hashes : Hash.t list;
}
(** An EIP-4844 transaction envelope.

    [to_] is required: blob transactions cannot create contracts.
    [blob_versioned_hashes] must be non-empty and every hash must start with the
    KZG version byte [0x01]. The blob sidecar is not represented. A node will
    reject a type-3 submission that lacks one; this library deliberately does
    not produce or accept sidecars. *)

type eip7702 = {
  chain_id : U256.t;
  nonce : U256.t;
  max_priority_fee_per_gas : U256.t;
  max_fee_per_gas : U256.t;
  gas : U256.t;
  to_ : Address.t;
  value : U256.t;
  data : string;
  access_list : access list;
  authorization_list : authorization list;
}
(** An EIP-7702 transaction. [to_] is required and [authorization_list] must be
    non-empty. *)

(** An unsigned transaction. *)
type unsigned =
  | Legacy of legacy
  | Eip2930 of eip2930
  | Eip1559 of eip1559
  | Eip4844 of eip4844
  | Eip7702 of eip7702

type signed
(** A signed transaction. The constructor is hidden so that a signed value
    always has a validated low-s signature. *)

(** The reason a transaction was rejected. *)
type error =
  | Rlp of Rlp.error
  | Empty_transaction
  | Unsupported_type of int
  | Expected_list of string
  | Expected_string of string
  | Wrong_field_count of { kind : string; expected : int; actual : int }
  | Invalid_address of string
  | Invalid_storage_key
  | Invalid_blob_hash_length of int
  | Invalid_integer of string
  | Integer_too_large of string
  | Missing_to of string
  | Invalid_v of U256.t
  | Invalid_chain_id
  | Chain_id_too_large
  | Invalid_y_parity of U256.t
  | Invalid_signature of Signature.error
  | High_s
  | Invalid_blob_hash of int
  | Empty_blob_hashes
  | Empty_authorization_list
  | Priority_fee_above_max_fee
  | Authorization_nonce_too_large

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val validate : unsigned -> (unit, error) result
(** [validate transaction] checks the structural rules that do not need state:
    nonce and gas fit in 64 bits, a typed chain id is positive, a legacy EIP-155
    chain id can be encoded, the priority fee does not exceed the max fee, a
    type-3 transaction has a destination and at least one KZG-versioned blob
    hash, and a type-4 transaction has a destination and a non-empty
    authorization list. *)

val sign_with : unsigned -> Signature.t -> (signed, error) result
(** [sign_with transaction signature] validates the transaction and attaches a
    low-s signature. A high [s] is rejected. *)

val unsigned : signed -> unsigned
(** [unsigned signed] is the envelope without its signature. *)

val signature : signed -> Signature.t
(** [signature signed] is the attached signature. *)

val signing_hash : unsigned -> (Hash.t, error) result
(** [signing_hash transaction] is the EIP-155, EIP-2718, or EIP-7702 signing
    digest. For a typed transaction it hashes the type byte followed by the
    unsigned payload. *)

val encode : signed -> string
(** [encode signed] is the EIP-2718 network encoding. A type-3 result is the
    bare envelope and does not include a blob sidecar. *)

val hash : signed -> Hash.t
(** [hash signed] is Keccak-256 of {!encode}. *)

val decode : ?limits:Rlp.limits -> string -> (signed, error) result
(** [decode ?limits bytes] parses a signed legacy or typed transaction. It
    accepts exactly one envelope and rejects trailing bytes through the RLP
    decoder. [limits] bounds the RLP decoder. A type-3 input is the bare
    envelope, not a network wrapper with a sidecar. *)

val sender : signed -> (Address.t, error) result
(** [sender signed] recovers the signer from the signing hash. This is an EC
    operation; it is not performed by {!decode}. *)

val chain_id : signed -> U256.t option
(** [chain_id signed] is [None] for a pre-EIP-155 legacy transaction and
    [Some id] otherwise. *)

val authorization_hash :
  chain_id:U256.t -> address:Address.t -> nonce:U256.t -> (Hash.t, error) result
(** [authorization_hash ~chain_id ~address ~nonce] is
    [keccak(0x05 || rlp([chain_id, address, nonce]))], the EIP-7702 signing
    digest. A nonce that does not fit in 64 bits is rejected. *)

val sign_authorization :
  secret_key:Signature.secret_key ->
  chain_id:U256.t ->
  address:Address.t ->
  nonce:U256.t ->
  (authorization, error) result
(** [sign_authorization ~secret_key ~chain_id ~address ~nonce] produces a low-s
    authorization tuple. *)

val authorization_signer : authorization -> (Address.t, error) result
(** [authorization_signer authorization] recovers the authority address. *)
