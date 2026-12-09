module Erc20 = [%wei.contract "abi/erc20.json"]

(* The ppx expands to the same typed calls as the Dune rule. *)
let (_ : ([ `View ], Wei.U256.t) Wei.Call.t) =
  Erc20.balance_of (Erc20.at Wei.Address.zero) Wei.Address.zero

let (_ : ([ `Nonpayable ], bool) Wei.Call.t) =
  Erc20.transfer (Erc20.at Wei.Address.zero) Wei.Address.zero Wei.U256.zero

let (_ : Wei.Log.filter) = Erc20.Transfer.filter ()
