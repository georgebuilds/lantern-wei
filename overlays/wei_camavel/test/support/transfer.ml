type t = { from : Wei.Address.t; to_ : Wei.Address.t; value : Wei.U256.t }

let topic = Wei.Keccak.hash "Transfer(address,address,uint256)"

let filter () =
  Wei.Log.filter ~topics:[ Wei.Log.One topic; Wei.Log.Any; Wei.Log.Any ] ()

let decode log =
  let ( let* ) = Result.bind in
  let* topics = Wei.Event.indexed_topics ~topic ~indexed:2 log in
  let* from = Wei.Event.indexed_value Wei.Abi.address ~index:0 topics in
  let* to_ = Wei.Event.indexed_value Wei.Abi.address ~index:1 topics in
  let* value = Wei.Event.decode_data Wei.Abi.uint256 log.data in
  Ok { from; to_; value }
