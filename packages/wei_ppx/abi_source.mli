open Wei

(** Loading an ABI from the formats that contract tools emit. *)

type t = {
  abi : Abi_json.contract;  (** The parsed and validated ABI entries. *)
  json : Yojson.Safe.t;  (** The ABI array as it appeared in the source file. *)
  source : string;  (** The input path, used in diagnostics and headers. *)
  label : string;  (** The artifact or contract name, when the file has one. *)
}

val load : ?contract:string -> string -> (t, Bindgen_error.t) result
(** [load ?contract path] reads a contract ABI.

    The accepted shapes are:

    - a plain ABI array;
    - a Foundry artifact with an [abi] member;
    - a Hardhat artifact with an [abi] member and a [contractName];
    - solc standard JSON output with a [contracts] member.

    [contract] selects one contract from solc standard JSON. It may be a
    contract name such as [Token] or a qualified [src/Token.sol:Token]. A
    standard-JSON file with several contracts requires it. *)

val contract_label : t -> string option
(** [contract_label source] is the artifact's contract name, when it has one. *)
