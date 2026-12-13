(* Exhaustive match over the legacy public request type at bd0912b. *)
open Wei

let name : type a. a Rpc.request -> string = function
  | Chain_id -> "eth_chainId"
  | Block_number -> "eth_blockNumber"
  | Balance _ -> "eth_getBalance"
  | Nonce _ -> "eth_getTransactionCount"
  | Gas_price -> "eth_gasPrice"
  | Fee_history _ -> "eth_feeHistory"
  | Call _ -> "eth_call"
  | Estimate_gas _ -> "eth_estimateGas"
  | Send_raw_transaction _ -> "eth_sendRawTransaction"
  | Transaction_by_hash _ -> "eth_getTransactionByHash"
  | Receipt_by_hash _ -> "eth_getTransactionReceipt"
  | Logs _ -> "eth_getLogs"
  | Subscribe _ -> "eth_subscribe"
  | Unsubscribe _ -> "eth_unsubscribe"
  | Block_by_number _ -> "eth_getBlockByNumber"
  | Block_by_hash _ -> "eth_getBlockByHash"

let nonce_at provider address =
  Wei_eio.Provider.request_at provider ~block:Block.Pending
    (Rpc.Nonce { address; block = Block.Latest })
