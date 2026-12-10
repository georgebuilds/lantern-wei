(** Camavel contract codecs for {!Wei.Address}, {!Wei.Hash}, and {!Wei.U256}.

    [Camavel_shared.Contract] has no 256-bit integer type and no Ethereum
    primitives, so this module supplies [Contract.custom] values for the three
    types that an application exposes through Camavel contracts. Each value has
    a fixture under [wei/] for [Contract_yojson.verify_custom_fixtures]; copy
    the overlay's [test/fixtures/contracts/wei] directory into the application's
    own fixtures directory.

    [WeiAddress] is the EIP-55 checksummed form. [WeiHash] is lowercase
    [0x]-prefixed hexadecimal. [WeiUint256] travels as a canonical decimal
    string, because a JSON number loses precision above 2^53. *)

module Wire = Camavel_shared.Contract.Wire
(** The Camavel wire codec module. *)

module Contract = Camavel_shared.Contract
(** The Camavel contract module. *)

val address : Wei.Address.t Contract.t
(** [address] encodes {!Wei.Address.t} as an EIP-55 checksummed string. *)

val hash : Wei.Hash.t Contract.t
(** [hash] encodes {!Wei.Hash.t} as lowercase [0x]-prefixed hexadecimal. *)

val uint256 : Wei.U256.t Contract.t
(** [uint256] encodes {!Wei.U256.t} as a decimal string. *)

val fixture_dir : string
(** [fixture_dir] is [wei], the directory, relative to an application's fixtures
    root, that holds the three round-trip fixtures. *)
