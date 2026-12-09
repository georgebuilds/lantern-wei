(* Section 8.2: a nonpayable function cannot be written with a value. *)
let token = Erc20.at Wei.Address.zero
let wallet : Wei_eio.Wallet.t = failwith "wallet"

let (_ : (Wei.Hash.t, Wei.Error.t) result) =
  Wei_eio.Provider.write_payable wallet ~value:Wei.U256.zero
    (Erc20.transfer token Wei.Address.zero Wei.U256.zero)
