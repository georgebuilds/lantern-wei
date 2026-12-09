(** Multicall3 encoding and decoding.

    {!t} is an applicative tree of calls. Calls with different result types
    combine with [let+] and [and+] from this module:

    {[
    let open Multicall in
    let+ balance =
      call ~target:usdc ~name:"balanceOf" ~returns:Abi.uint256
        Abi.[ address ]
        (fun encode -> encode owner)
    and+ supply =
      call ~target:usdc ~name:"totalSupply" ~returns:Abi.uint256
        Abi.[]
        (fun encode -> encode)
    in
    (balance, supply)
    ]}

    The tree is encoded as one [aggregate3] call, or as [aggregate3Value] when
    any call carries a value. A failed sub-call is reported per call by
    {!outcomes}; {!decode} returns the first failed call as {!Call_failed}. *)

val address : Address.t
(** The canonical Multicall3 address,
    [0xcA11bde05977b3631167028862bE2a173976CA11]. *)

val aggregate3_selector : string
(** The four-byte [aggregate3] selector. *)

val aggregate3_selector_hex : string
(** [aggregate3_selector] as [0x]-prefixed hex, [0x82ad56cb]. *)

val aggregate3_value_selector : string
(** The four-byte [aggregate3Value] selector. *)

val aggregate3_value_selector_hex : string
(** [aggregate3_value_selector] as [0x]-prefixed hex, [0x174dea71]. *)

type 'a t
(** A tree of calls that produces ['a]. *)

type call_info = {
  target : Address.t;  (** The contract to call. *)
  allow_failure : bool;
      (** Whether [aggregate3] may continue after a failure. *)
  value : U256.t option;  (** The value attached by [aggregate3Value]. *)
  calldata : string;  (** The selector followed by the ABI-encoded arguments. *)
}
(** One encoded sub-call. *)

type failure = {
  index : int;  (** The position of the failed call in the batch. *)
  target : Address.t;
  return_data : string;  (** The raw revert data. *)
  revert : Error.revert;  (** The classified revert. *)
}
(** A failed sub-call. *)

type error =
  | Encode of { index : int; target : Address.t; error : Abi.error }
      (** A sub-call could not be ABI-encoded. *)
  | Batch_encode of Abi.error
      (** The aggregate wrapper could not be encoded. This is a library
          invariant failure; it should not happen for valid witnesses. *)
  | Call_failed of failure  (** A sub-call failed. *)
  | Decode of { index : int; target : Address.t; reason : string }
      (** A successful sub-call's return data did not decode. [index = -1] means
          the aggregate response itself was malformed. *)
  | Wrong_result_count of { expected : int; actual : int }
      (** The node returned a different number of results. *)
  | Value_overflow  (** The sum of the values does not fit 256 bits. *)

val call :
  ?allow_failure:bool ->
  ?value:U256.t ->
  target:Address.t ->
  name:string ->
  returns:'r Abi.ty ->
  ('k, (string, Abi.error) result) Abi.params ->
  ('k -> (string, Abi.error) result) ->
  'r t
(** [call ~target ~name ~returns params apply] describes one call. [name] and
    [params] produce the selector, and [apply] receives the curried ABI encoder
    and applies the arguments:

    {[
    call ~target:usdc ~name:"balanceOf" ~returns:Abi.uint256
      Abi.[ address ]
      (fun encode -> encode owner)
    ]}

    A zero-argument call passes [Abi.[]] and [Fun.id]. [allow_failure] defaults
    to [true]. A [value] switches the batch to [aggregate3Value]. *)

val pure : 'a -> 'a t
(** [pure value] lifts a value into the applicative. *)

val map : ('a -> 'b) -> 'a t -> 'b t
(** [map f tree] applies [f] to the tree's result. *)

val both : 'a t -> 'b t -> ('a * 'b) t
(** [both left right] runs both trees and returns their results. *)

val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
(** [let+ value = tree in expression] is {!map}. *)

val ( and+ ) : 'a t -> 'b t -> ('a * 'b) t
(** [and+] is {!both}. *)

val calls : 'a t -> (call_info list, error) result
(** [calls tree] encodes every leaf in order. *)

val total_value : 'a t -> (U256.t, error) result
(** [total_value tree] is the sum of the values of all leaves. It is zero when
    no call carries a value. *)

val calldata : 'a t -> (string, error) result
(** [calldata tree] is the complete Multicall3 calldata: [aggregate3] or
    [aggregate3Value] with the encoded calls. *)

val outcomes : 'a t -> string -> ((bool * string) list, error) result
(** [outcomes tree return_data] decodes the raw [(bool, bytes)[]] response
    without interpreting the per-call values. *)

val decode : 'a t -> string -> ('a, error) result
(** [decode tree return_data] decodes the batch and returns the tree's result. A
    failed or undecodable sub-call is returned as {!Call_failed} or {!Decode}.
*)

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a diagnostic form. *)
