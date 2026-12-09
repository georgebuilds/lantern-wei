(* Section 8.2: a view call cannot be written. *)
let token = Erc20.at Wei.Address.zero
let wallet : Wei_eio.Wallet.t = failwith "wallet"

let (_ : (Wei.Hash.t, Wei.Error.t) result) =
  Wei_eio.Provider.write wallet (Erc20.balance_of token Wei.Address.zero)
