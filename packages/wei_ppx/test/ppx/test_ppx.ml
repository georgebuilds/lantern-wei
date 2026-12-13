module Erc20 = [%wei.contract "abi/erc20.json"]

(* The ppx expands to the same typed calls as the Dune rule. *)
let (_ : ([ `View ], Wei.U256.t) Wei.Call.t) =
  Erc20.balance_of (Erc20.at Wei.Address.zero) Wei.Address.zero

let (_ : ([ `Nonpayable ], bool) Wei.Call.t) =
  Erc20.transfer (Erc20.at Wei.Address.zero) Wei.Address.zero Wei.U256.zero

let (_ : Wei.Log.filter) = Erc20.Transfer.filter ()

module Solidity_ids = [%wei.contract "abi/solidity_identifiers.json"]

let (_ : ([ `Nonpayable ], bool) Wei.Call.t) =
  Solidity_ids.init_v2
    (Solidity_ids.at Wei.Address.zero)
    Wei.Address.zero Wei.U256.zero

let (_ : ([ `View ], unit) Wei.Call.t) =
  Solidity_ids.value (Solidity_ids.at Wei.Address.zero)

let (_ : Wei.Log.filter) =
  Solidity_ids.Event_initialized.filter ~_sender:[ Wei.Address.zero ] ()

let (_ : Wei.Log.filter) = Solidity_ids.Event_updated.filter ()

let (_ : Solidity_ids.error) =
  Solidity_ids.Error_unauthorized { _caller = Wei.Address.zero }

let (_ : Solidity_ids.error) = Solidity_ids.Error_paused
