(* Section 8.2: a nonpayable call cannot be read. *)
let token = Erc20.at Wei.Address.zero
let provider : Wei_eio.Provider.t = failwith "provider"

let (_ : (Wei.U256.t, Wei.Error.t) result) =
  Wei_eio.Provider.read provider
    (Erc20.transfer token Wei.Address.zero Wei.U256.zero)
