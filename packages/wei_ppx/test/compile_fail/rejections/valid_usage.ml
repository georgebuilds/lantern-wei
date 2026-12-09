(* The accepted side of section 8.2 typechecks. *)
let token = Erc20.at Wei.Address.zero
let provider : Wei_eio.Provider.t = failwith "provider"
let wallet : Wei_eio.Wallet.t = failwith "wallet"
let recipient = Wei.Address.zero
let amount = Wei.U256.zero

let (_ : (Wei.U256.t, Wei.Error.t) result) =
  Wei_eio.Provider.read provider (Erc20.balance_of token recipient)

let (_ : (Wei.Hash.t, Wei.Error.t) result) =
  Wei_eio.Provider.write wallet (Erc20.transfer token recipient amount)
