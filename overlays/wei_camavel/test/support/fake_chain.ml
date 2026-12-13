type block = {
  number : int64;
  hash : Wei.Hash.t;
  parent : Wei.Hash.t;
  logs : Wei.Log.t list;
}

type t = {
  mutable canonical : block list;
  orphans : (string, block) Hashtbl.t;
  mutable finalized : int64;
}

let zero_hash =
  match Wei.Hash.of_hex ("0x" ^ String.make 64 '0') with
  | Ok hash -> hash
  | Error error -> failwith (Format.asprintf "%a" Wei.Hash.pp_error error)

let hash_of_seed seed =
  match Wei.Hash.of_hex ("0x" ^ Z.format "%064x" (Z.of_int seed)) with
  | Ok hash -> hash
  | Error error -> failwith (Format.asprintf "%a" Wei.Hash.pp_error error)

let address_of_int seed =
  match Wei.Address.of_string ("0x" ^ Z.format "%040x" (Z.of_int seed)) with
  | Ok address -> address
  | Error error -> failwith (Format.asprintf "%a" Wei.Address.pp_error error)

let create () = { canonical = []; orphans = Hashtbl.create 16; finalized = 0L }

let header block =
  {
    Wei.Block.number = Z.of_int64 block.number;
    hash = block.hash;
    parent_hash = block.parent;
    timestamp = Z.of_int64 block.number;
    gas_limit = Z.of_int 30_000_000;
    gas_used = Z.zero;
    base_fee_per_gas = None;
    miner = Wei.Address.zero;
    state_root = block.hash;
    transactions_root = block.hash;
    receipts_root = block.hash;
    logs_bloom = String.make 256 '\000';
    difficulty = Wei.U256.zero;
    mix_hash = block.hash;
    nonce = String.make 8 '\000';
    extra_data = "";
    size = None;
    total_difficulty = None;
    blob_gas_used = None;
    excess_blob_gas = None;
    parent_beacon_block_root = None;
    requests_hash = None;
    withdrawals_root = None;
  }

let as_block block =
  { Wei.Block.header = header block; transaction_hashes = [] }

let make_log block ~log_index ~from ~to_ ~value =
  let topic = Wei.Keccak.hash "Transfer(address,address,uint256)" in
  let indexed address =
    match Wei.Abi.indexed_topic Wei.Abi.address address with
    | Ok hash -> hash
    | Error error -> failwith (Format.asprintf "%a" Wei.Abi.pp_error error)
  in
  let data =
    match Wei.Abi.encode Wei.Abi.uint256 value with
    | Ok data -> data
    | Error error -> failwith (Format.asprintf "%a" Wei.Abi.pp_error error)
  in
  {
    Wei.Log.address = address_of_int 999;
    topics = [ topic; indexed from; indexed to_ ];
    data;
    block_number = Z.of_int64 block.number;
    block_hash = block.hash;
    transaction_hash = hash_of_seed (Int64.to_int block.number * 1000);
    transaction_index = Z.zero;
    log_index = Z.of_int log_index;
    removed = false;
  }

let set_chain t ~finalized entries =
  List.iter
    (fun block -> Hashtbl.replace t.orphans (Wei.Hash.to_hex block.hash) block)
    t.canonical;
  let parent = ref zero_hash in
  let canonical = ref [] in
  List.iter
    (fun (number, seed, transfers) ->
      let hash = hash_of_seed seed in
      let block = { number; hash; parent = !parent; logs = [] } in
      let logs =
        List.mapi
          (fun index (from, to_, value) ->
            make_log block ~log_index:index ~from ~to_ ~value)
          transfers
      in
      let block = { block with logs } in
      canonical := block :: !canonical;
      parent := hash)
    entries;
  t.canonical <- List.rev !canonical;
  t.finalized <- finalized;
  List.iter
    (fun block -> Hashtbl.replace t.orphans (Wei.Hash.to_hex block.hash) block)
    t.canonical

let head t =
  match List.rev t.canonical with [] -> None | block :: _ -> Some block

let find_number t number =
  List.find_opt (fun block -> Int64.equal block.number number) t.canonical

let find_hash t hash =
  match Hashtbl.find_opt t.orphans (Wei.Hash.to_hex hash) with
  | Some block -> Some block
  | None ->
      List.find_opt (fun block -> Wei.Hash.equal block.hash hash) t.canonical

let request_field body name =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let request_id body =
  match request_field body "id" with Some id -> id | None -> `Null

let request_method body =
  match request_field body "method" with
  | Some (`String method_) -> method_
  | _ -> failwith "the fake chain received a request without a method"

let request_params body =
  match request_field body "params" with
  | Some (`List params) -> params
  | _ -> []

let result body value =
  `Assoc
    [ ("jsonrpc", `String "2.0"); ("id", request_id body); ("result", value) ]
  |> Yojson.Safe.to_string

let quantity text =
  match Wei.Hex.decode_quantity text with
  | Ok value -> value
  | Error error ->
      failwith (Format.asprintf "invalid quantity: %a" Wei.Hex.pp_error error)

let block_json block = Wei.Block.to_json (as_block block)

let transport ?(block_available = fun _ -> true) ?(on_get_logs = fun () -> ()) t
    =
  Wei_eio.Transport.of_fun ~name:"fake-chain" (fun body ->
      Ok
        (match request_method body with
        | "eth_chainId" -> result body (`String "0x1")
        | "eth_blockNumber" -> (
            match head t with
            | None -> result body (`String "0x0")
            | Some block ->
                result body
                  (`String (Wei.Hex.encode_quantity (Z.of_int64 block.number))))
        | "eth_getBlockByNumber" -> (
            match request_params body with
            | `String tag :: _ -> (
                match Wei.Block.decode_tag tag with
                | Ok Wei.Block.Finalized -> (
                    match find_number t t.finalized with
                    | Some block -> result body (block_json block)
                    | None -> result body `Null)
                | Ok Wei.Block.Latest -> (
                    match head t with
                    | Some block -> result body (block_json block)
                    | None -> result body `Null)
                | Ok (Wei.Block.Number number) -> (
                    let number = Z.to_int64 number in
                    match
                      if block_available number then find_number t number
                      else None
                    with
                    | Some block -> result body (block_json block)
                    | None -> result body `Null)
                | _ -> result body `Null)
            | _ -> result body `Null)
        | "eth_getBlockByHash" -> (
            match request_params body with
            | `String text :: _ -> (
                match Wei.Hash.of_hex text with
                | Error _ -> result body `Null
                | Ok hash -> (
                    match find_hash t hash with
                    | Some block -> result body (block_json block)
                    | None -> result body `Null))
            | _ -> result body `Null)
        | "eth_getLogs" -> (
            on_get_logs ();
            match request_params body with
            | `Assoc fields :: _ ->
                let from_block =
                  match List.assoc_opt "fromBlock" fields with
                  | Some (`String text) -> quantity text
                  | _ -> Z.zero
                in
                let to_block =
                  match List.assoc_opt "toBlock" fields with
                  | Some (`String text) -> quantity text
                  | _ -> from_block
                in
                let logs =
                  List.concat_map
                    (fun block ->
                      if
                        Z.compare (Z.of_int64 block.number) from_block >= 0
                        && Z.compare (Z.of_int64 block.number) to_block <= 0
                      then block.logs
                      else [])
                    t.canonical
                in
                result body (`List (List.map Wei.Log.to_json logs))
            | _ -> result body (`List []))
        | method_ -> failwith ("unexpected method " ^ method_)))

let address = address_of_int
let number block = block.number
let hash block = block.hash
