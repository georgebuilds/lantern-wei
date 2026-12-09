(** The Eio JSON-RPC provider.

    This module re-exports {!Provider_core} and adds the typed write helpers
    that delegate to {!Wallet}. Use this module rather than {!Provider_core}. *)

open Wei
include module type of Provider_core

val write :
  Wallet.t ->
  ?gas:U256.t ->
  ?gas_price:U256.t ->
  ([< `Nonpayable | `Payable ], 'a) Call.t ->
  (Hash.t, Error.t) result
(** [write wallet ?gas ?gas_price call] is {!Wallet.write}. It is available here
    because a typed write starts from a provider-facing wallet. *)

val write_payable :
  Wallet.t ->
  value:U256.t ->
  ?gas:U256.t ->
  ?gas_price:U256.t ->
  ([ `Payable ], 'a) Call.t ->
  (Hash.t, Error.t) result
(** [write_payable wallet ~value ?gas ?gas_price call] is
    {!Wallet.write_payable}. *)
