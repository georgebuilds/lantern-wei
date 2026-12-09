(* Section 8.2: the recipient and the amount cannot be swapped. *)
let token = Erc20.at Wei.Address.zero

let (_ : ([ `Nonpayable ], bool) Wei.Call.t) =
  Erc20.transfer token Wei.U256.zero Wei.Address.zero
