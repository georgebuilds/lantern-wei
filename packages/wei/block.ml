type tag = Earliest | Latest | Pending | Safe | Finalized | Number of Z.t

type header = {
  number : Z.t;
  hash : Hash.t;
  parent_hash : Hash.t;
  timestamp : Z.t;
  gas_limit : Z.t;
  gas_used : Z.t;
  base_fee_per_gas : U256.t option;
  miner : Address.t;
  state_root : Hash.t;
  transactions_root : Hash.t;
  receipts_root : Hash.t;
  logs_bloom : string;
  difficulty : U256.t;
  mix_hash : Hash.t;
  nonce : string;
  extra_data : string;
  size : Z.t option;
  total_difficulty : U256.t option;
  blob_gas_used : Z.t option;
  excess_blob_gas : Z.t option;
  parent_beacon_block_root : Hash.t option;
  requests_hash : Hash.t option;
  withdrawals_root : Hash.t option;
}

type t = { header : header; transaction_hashes : Hash.t list }

let encode_tag = function
  | Earliest -> "earliest"
  | Latest -> "latest"
  | Pending -> "pending"
  | Safe -> "safe"
  | Finalized -> "finalized"
  | Number number ->
      if Z.sign number < 0 then invalid_arg "Block.encode_tag: negative number";
      Hex.encode_quantity number

let decode_tag = function
  | "earliest" -> Ok Earliest
  | "latest" -> Ok Latest
  | "pending" -> Ok Pending
  | "safe" -> Ok Safe
  | "finalized" -> Ok Finalized
  | text -> (
      match Hex.decode_quantity text with
      | Ok number -> Ok (Number number)
      | Error error ->
          Error
            (Format.asprintf "block tag is not a known tag or a quantity: %a"
               Hex.pp_error error))

let ( let* ) = Result.bind
let field_quantity path name json = Json.field path name Json.quantity json
let field_u256 path name json = Json.field path name Json.u256 json
let field_hash path name json = Json.field path name Json.hash json
let field_address path name json = Json.field path name Json.address json
let field_data path name json = Json.field path name Json.data json

let optional_field decode path name json =
  match Json.member name json with
  | None | Some `Null -> Ok None
  | Some value -> (
      match decode (path ^ "." ^ name) value with
      | Ok value -> Ok (Some value)
      | Error _ as error -> error)

let header_of_json json =
  let* number = field_quantity "block" "number" json in
  let* hash = field_hash "block" "hash" json in
  let* parent_hash = field_hash "block" "parentHash" json in
  let* timestamp = field_quantity "block" "timestamp" json in
  let* gas_limit = field_quantity "block" "gasLimit" json in
  let* gas_used = field_quantity "block" "gasUsed" json in
  let* base_fee_per_gas =
    optional_field Json.u256 "block" "baseFeePerGas" json
  in
  let* miner = field_address "block" "miner" json in
  let* state_root = field_hash "block" "stateRoot" json in
  let* transactions_root = field_hash "block" "transactionsRoot" json in
  let* receipts_root = field_hash "block" "receiptsRoot" json in
  let* logs_bloom = field_data "block" "logsBloom" json in
  let* difficulty = field_u256 "block" "difficulty" json in
  let* mix_hash = field_hash "block" "mixHash" json in
  let* nonce = field_data "block" "nonce" json in
  let* extra_data = field_data "block" "extraData" json in
  let* size = optional_field Json.quantity "block" "size" json in
  let* total_difficulty =
    optional_field Json.u256 "block" "totalDifficulty" json
  in
  let* blob_gas_used =
    optional_field Json.quantity "block" "blobGasUsed" json
  in
  let* excess_blob_gas =
    optional_field Json.quantity "block" "excessBlobGas" json
  in
  let* parent_beacon_block_root =
    optional_field Json.hash "block" "parentBeaconBlockRoot" json
  in
  let* requests_hash = optional_field Json.hash "block" "requestsHash" json in
  let* withdrawals_root =
    optional_field Json.hash "block" "withdrawalsRoot" json
  in
  if String.length nonce <> 8 then
    Error
      (Format.asprintf "block.nonce must be 8 bytes, not %d"
         (String.length nonce))
  else if String.length logs_bloom <> 256 then
    Error
      (Format.asprintf "block.logsBloom must be 256 bytes, not %d"
         (String.length logs_bloom))
  else
    Ok
      {
        number;
        hash;
        parent_hash;
        timestamp;
        gas_limit;
        gas_used;
        base_fee_per_gas;
        miner;
        state_root;
        transactions_root;
        receipts_root;
        logs_bloom;
        difficulty;
        mix_hash;
        nonce;
        extra_data;
        size;
        total_difficulty;
        blob_gas_used;
        excess_blob_gas;
        parent_beacon_block_root;
        requests_hash;
        withdrawals_root;
      }

let of_json json =
  let* header = header_of_json json in
  let* transactions =
    Json.field_list "block" "transactions"
      (fun value ->
        match value with
        | `String text -> (
            match Hash.of_hex text with
            | Ok hash -> Ok hash
            | Error error ->
                Error
                  (Format.asprintf "transaction hash is invalid: %a"
                     Hash.pp_error error))
        | `Assoc _ ->
            Error
              "full transaction objects are not supported; request the block \
               with hashes only"
        | _ -> Error "transaction must be a hash string")
      json
  in
  Ok { header; transaction_hashes = transactions }

let hex_data = Hex.encode
let quantity_to_json = Hex.encode_quantity

let header_to_json header =
  `Assoc
    [
      ("number", `String (quantity_to_json header.number));
      ("hash", `String (Hash.to_hex header.hash));
      ("parentHash", `String (Hash.to_hex header.parent_hash));
      ("timestamp", `String (quantity_to_json header.timestamp));
      ("gasLimit", `String (quantity_to_json header.gas_limit));
      ("gasUsed", `String (quantity_to_json header.gas_used));
      ( "baseFeePerGas",
        match header.base_fee_per_gas with
        | None -> `Null
        | Some value -> `String (U256.to_hex value) );
      ("miner", `String (Address.to_hex header.miner));
      ("stateRoot", `String (Hash.to_hex header.state_root));
      ("transactionsRoot", `String (Hash.to_hex header.transactions_root));
      ("receiptsRoot", `String (Hash.to_hex header.receipts_root));
      ("logsBloom", `String (hex_data header.logs_bloom));
      ("difficulty", `String (U256.to_hex header.difficulty));
      ("mixHash", `String (Hash.to_hex header.mix_hash));
      ("nonce", `String (hex_data header.nonce));
      ("extraData", `String (hex_data header.extra_data));
      ( "size",
        match header.size with
        | None -> `Null
        | Some value -> `String (quantity_to_json value) );
      ( "totalDifficulty",
        match header.total_difficulty with
        | None -> `Null
        | Some value -> `String (U256.to_hex value) );
      ( "blobGasUsed",
        match header.blob_gas_used with
        | None -> `Null
        | Some value -> `String (quantity_to_json value) );
      ( "excessBlobGas",
        match header.excess_blob_gas with
        | None -> `Null
        | Some value -> `String (quantity_to_json value) );
      ( "parentBeaconBlockRoot",
        match header.parent_beacon_block_root with
        | None -> `Null
        | Some value -> `String (Hash.to_hex value) );
      ( "requestsHash",
        match header.requests_hash with
        | None -> `Null
        | Some value -> `String (Hash.to_hex value) );
      ( "withdrawalsRoot",
        match header.withdrawals_root with
        | None -> `Null
        | Some value -> `String (Hash.to_hex value) );
    ]

let to_json block =
  let (`Assoc fields) = header_to_json block.header in
  `Assoc
    (fields
    @ [
        ( "transactions",
          `List
            (List.map
               (fun hash -> `String (Hash.to_hex hash))
               block.transaction_hashes) );
      ])

let equal_tag left right =
  match (left, right) with
  | Earliest, Earliest
  | Latest, Latest
  | Pending, Pending
  | Safe, Safe
  | Finalized, Finalized ->
      true
  | Number left, Number right -> Z.equal left right
  | _ -> false

let equal_header left right =
  Z.equal left.number right.number
  && Hash.equal left.hash right.hash
  && Hash.equal left.parent_hash right.parent_hash
  && Z.equal left.timestamp right.timestamp
  && Z.equal left.gas_limit right.gas_limit
  && Z.equal left.gas_used right.gas_used
  && Option.equal U256.equal left.base_fee_per_gas right.base_fee_per_gas
  && Address.equal left.miner right.miner
  && Hash.equal left.state_root right.state_root
  && Hash.equal left.transactions_root right.transactions_root
  && Hash.equal left.receipts_root right.receipts_root
  && String.equal left.logs_bloom right.logs_bloom
  && U256.equal left.difficulty right.difficulty
  && Hash.equal left.mix_hash right.mix_hash
  && String.equal left.nonce right.nonce
  && String.equal left.extra_data right.extra_data
  && Option.equal Z.equal left.size right.size
  && Option.equal U256.equal left.total_difficulty right.total_difficulty
  && Option.equal Z.equal left.blob_gas_used right.blob_gas_used
  && Option.equal Z.equal left.excess_blob_gas right.excess_blob_gas
  && Option.equal Hash.equal left.parent_beacon_block_root
       right.parent_beacon_block_root
  && Option.equal Hash.equal left.requests_hash right.requests_hash
  && Option.equal Hash.equal left.withdrawals_root right.withdrawals_root

let equal left right =
  equal_header left.header right.header
  && List.equal Hash.equal left.transaction_hashes right.transaction_hashes

let pp_tag ppf = function
  | Earliest -> Format.pp_print_string ppf "earliest"
  | Latest -> Format.pp_print_string ppf "latest"
  | Pending -> Format.pp_print_string ppf "pending"
  | Safe -> Format.pp_print_string ppf "safe"
  | Finalized -> Format.pp_print_string ppf "finalized"
  | Number number -> Format.fprintf ppf "%s" (Z.to_string number)

let pp ppf block =
  Format.fprintf ppf "block %s (%s), %d transaction(s)"
    (Z.to_string block.header.number)
    (Hash.to_hex block.header.hash)
    (List.length block.transaction_hashes)
