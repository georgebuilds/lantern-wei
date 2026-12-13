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

type access = {
  address : Address.t;  (** The account whose storage is accessed. *)
  storage_keys : Hash.t list;  (** The accessed storage slots. *)
}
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
  chain_id : U256.t option;  (** [None] is pre-EIP-155. *)
  nonce : U256.t;  (** The account nonce. *)
  gas_price : U256.t;  (** The legacy gas price. *)
  gas : U256.t;  (** The gas limit. *)
  to_ : Address.t option;  (** [None] creates a contract. *)
  value : U256.t;  (** Ether value in wei. *)
  data : string;  (** Calldata or init code. *)
}
(** A legacy transaction. [chain_id = None] is pre-EIP-155; [Some chain_id]
    signs the EIP-155 payload and encodes [v = chain_id * 2 + 35 + parity]. *)

type eip2930 = {
  chain_id : U256.t;  (** The expected chain. *)
  nonce : U256.t;  (** The account nonce. *)
  gas_price : U256.t;  (** The gas price. *)
  gas : U256.t;  (** The gas limit. *)
  to_ : Address.t option;  (** [None] creates a contract. *)
  value : U256.t;  (** Ether value in wei. *)
  data : string;  (** Calldata or init code. *)
  access_list : access list;  (** The declared storage accesses. *)
}
(** An EIP-2930 transaction. *)

type eip1559 = {
  chain_id : U256.t;  (** The expected chain. *)
  nonce : U256.t;  (** The account nonce. *)
  max_priority_fee_per_gas : U256.t;  (** The validator tip. *)
  max_fee_per_gas : U256.t;  (** The fee cap. *)
  gas : U256.t;  (** The gas limit. *)
  to_ : Address.t option;  (** [None] creates a contract. *)
  value : U256.t;  (** Ether value in wei. *)
  data : string;  (** Calldata or init code. *)
  access_list : access list;  (** The declared storage accesses. *)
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
  chain_id : U256.t;  (** The expected chain. *)
  nonce : U256.t;  (** The account nonce. *)
  max_priority_fee_per_gas : U256.t;  (** The validator tip. *)
  max_fee_per_gas : U256.t;  (** The fee cap. *)
  gas : U256.t;  (** The gas limit. *)
  to_ : Address.t;  (** The destination; creation is not allowed. *)
  value : U256.t;  (** Ether value in wei. *)
  data : string;  (** Calldata. *)
  access_list : access list;  (** The declared storage accesses. *)
  authorization_list : authorization list;  (** Delegation authorizations. *)
}
(** An EIP-7702 transaction. [to_] is required and [authorization_list] must be
    non-empty. *)

(** An unsigned transaction. *)
type unsigned =
  | Legacy of legacy  (** Pre-EIP-155 or EIP-155 legacy transaction. *)
  | Eip2930 of eip2930  (** Access-list transaction. *)
  | Eip1559 of eip1559  (** Fee-market transaction. *)
  | Eip4844 of eip4844  (** Blob transaction envelope, without a sidecar. *)
  | Eip7702 of eip7702  (** Authorization-list transaction. *)

type signed
(** A signed transaction. The constructor is hidden so that a signed value
    always has a validated low-s signature. *)

(** The reason a transaction was rejected. *)
type error =
  | Rlp of Rlp.error  (** The RLP decoder rejected the bytes. *)
  | Empty_transaction  (** The input was empty. *)
  | Unsupported_type of int  (** The EIP-2718 type byte is unknown. *)
  | Expected_list of string  (** A field that must be a list is not. *)
  | Expected_string of string  (** A field that must be a string is not. *)
  | Wrong_field_count of { kind : string; expected : int; actual : int }
      (** An envelope or access-list entry has the wrong arity. *)
  | Invalid_address of string  (** An address is not 20 bytes or empty. *)
  | Invalid_storage_key  (** An access-list storage key is not 32 bytes. *)
  | Invalid_blob_hash_length of int
      (** A blob versioned hash is not 32 bytes. *)
  | Invalid_integer of string
      (** An integer has a leading zero or is otherwise non-canonical. *)
  | Integer_too_large of string  (** A field does not fit its bound. *)
  | Missing_to of string
      (** A type-3 or type-4 transaction has no destination. *)
  | Invalid_v of U256.t  (** A legacy [v] is not 27, 28, or at least 35. *)
  | Invalid_chain_id  (** The chain id is zero. *)
  | Chain_id_too_large  (** The chain id cannot be encoded in an EIP-155 [v]. *)
  | Invalid_y_parity of U256.t  (** A typed y-parity is not 0 or 1. *)
  | Invalid_signature of Signature.error  (** The scalars are invalid. *)
  | High_s  (** EIP-2 requires a low [s]. *)
  | Invalid_blob_hash of int
      (** A blob hash does not start with the KZG version byte. *)
  | Empty_blob_hashes  (** A type-3 transaction has no blob hashes. *)
  | Empty_authorization_list  (** A type-4 transaction has no authorizations. *)
  | Priority_fee_above_max_fee  (** The EIP-1559 fee relation is violated. *)
  | Authorization_nonce_too_large
      (** An authorization nonce does not fit in 64 bits. *)
  | Authorization_chain_id_mismatch of { expected : U256.t; actual : U256.t }
      (** An EIP-7702 authorization specifies a non-zero chain id different from
          the transaction chain id. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val validate : unsigned -> (unit, error) result
(** [validate transaction] checks the structural rules that do not need state:
    nonce and gas fit in 64 bits, a typed chain id is positive, a legacy EIP-155
    chain id can be encoded, the priority fee does not exceed the max fee, a
    type-3 transaction has a destination and at least one KZG-versioned blob
    hash, and a type-4 transaction has a destination and a non-empty
    authorization list. *)

val validate_for_signing : unsigned -> (unit, error) result
(** [validate_for_signing transaction] runs {!validate} and additionally checks
    signing preflight obligations: every EIP-7702 authorization must have a
    chain id of zero or equal to the transaction chain id, because on-chain
    execution skips wrong-chain authorizations without failing the envelope. *)

val sign_with : unsigned -> Signature.t -> (signed, error) result
(** [sign_with transaction signature] validates the transaction with
    {!validate_for_signing} and attaches a low-s signature. A high [s] or a
    wrong-chain EIP-7702 authorization is rejected. *)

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
    envelope, not a network wrapper with a sidecar. A valid type-4 envelope
    containing a wrong-chain authorization still decodes, matching consensus
    rules where wrong-chain authorizations are skipped during execution. *)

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

val equal_access : access -> access -> bool
(** Structural equality of an access-list entry. *)

val equal_authorization : authorization -> authorization -> bool
(** Structural equality, including the signature scalars and parity. *)

val equal_unsigned : unsigned -> unsigned -> bool
(** Structural equality. Different envelope types are never equal. *)

val equal_signed : signed -> signed -> bool
(** [equal_signed left right] compares the unsigned envelope and the signature.
*)

val pp_access : Format.formatter -> access -> unit
(** [pp_access formatter entry] prints a diagnostic summary. *)

val pp_authorization : Format.formatter -> authorization -> unit
(** [pp_authorization formatter authorization] prints a diagnostic summary. *)

val pp_unsigned : Format.formatter -> unsigned -> unit
(** [pp_unsigned formatter transaction] prints a one-line diagnostic summary. It
    does not print the data bytes. *)

val pp_signed : Format.formatter -> signed -> unit
(** [pp_signed formatter transaction] prints the unsigned summary and the
    signature. *)
