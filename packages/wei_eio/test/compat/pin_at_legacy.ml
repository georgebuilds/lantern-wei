open Wei

let read provider =
  let pin = Rpc.State_block.by_hash ~require_canonical:true Hash.zero in
  Wei_eio.Provider.request_at provider ~block:pin
    (Rpc.Balance { address = Address.zero; block = Block.Latest })
