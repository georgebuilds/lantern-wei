type status = Success | Failure | Unknown of Z.t

type t = {
  transaction_hash : Hash.t;
  transaction_index : Z.t;
  block_hash : Hash.t;
  block_number : Z.t;
  from : Address.t;
  to_ : Address.t option;
  cumulative_gas_used : Z.t;
  gas_used : Z.t;
  effective_gas_price : Z.t option;
  contract_address : Address.t option;
  logs : Log.t list;
  logs_bloom : string;
  status : status;
  type_ : Z.t option;
  root : Hash.t option;
}

let ( let* ) = Result.bind
let field_quantity path name json = Json.field path name Json.quantity json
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

let of_json json =
  let* transaction_hash = field_hash "receipt" "transactionHash" json in
  let* transaction_index = field_quantity "receipt" "transactionIndex" json in
  let* block_hash = field_hash "receipt" "blockHash" json in
  let* block_number = field_quantity "receipt" "blockNumber" json in
  let* from = field_address "receipt" "from" json in
  let* to_ = optional_field Json.address "receipt" "to" json in
  let* cumulative_gas_used =
    field_quantity "receipt" "cumulativeGasUsed" json
  in
  let* gas_used = field_quantity "receipt" "gasUsed" json in
  let* effective_gas_price =
    optional_field Json.quantity "receipt" "effectiveGasPrice" json
  in
  let* contract_address =
    optional_field Json.address "receipt" "contractAddress" json
  in
  let* logs =
    Json.field_list "receipt" "logs"
      (fun value ->
        match Log.of_json value with
        | Ok log -> Ok log
        | Error reason -> Error reason)
      json
  in
  let* logs_bloom = field_data "receipt" "logsBloom" json in
  let* status =
    match Json.member "status" json with
    | Some (`String text) -> (
        match Hex.decode_quantity text with
        | Ok number when Z.equal number Z.zero -> Ok Failure
        | Ok number when Z.equal number Z.one -> Ok Success
        | Ok number -> Ok (Unknown number)
        | Error error ->
            Error
              (Format.asprintf "receipt.status is not a quantity: %a"
                 Hex.pp_error error))
    | Some `Null | None -> Ok (Unknown Z.zero)
    | Some _ -> Error "receipt.status must be a quantity"
  in
  let* type_ = optional_field Json.quantity "receipt" "type" json in
  let* root = optional_field Json.hash "receipt" "root" json in
  if String.length logs_bloom <> 256 then
    Error
      (Format.asprintf "receipt.logsBloom must be 256 bytes, not %d"
         (String.length logs_bloom))
  else
    Ok
      {
        transaction_hash;
        transaction_index;
        block_hash;
        block_number;
        from;
        to_;
        cumulative_gas_used;
        gas_used;
        effective_gas_price;
        contract_address;
        logs;
        logs_bloom;
        status;
        type_;
        root;
      }

let status_to_json = function
  | Success -> Some (`String "0x1")
  | Failure -> Some (`String "0x0")
  | Unknown value when Z.equal value Z.zero -> None
  | Unknown value -> Some (`String (Hex.encode_quantity value))

let to_json receipt =
  `Assoc
    ([
       ("transactionHash", `String (Hash.to_hex receipt.transaction_hash));
       ( "transactionIndex",
         `String (Hex.encode_quantity receipt.transaction_index) );
       ("blockHash", `String (Hash.to_hex receipt.block_hash));
       ("blockNumber", `String (Hex.encode_quantity receipt.block_number));
       ("from", `String (Address.to_hex receipt.from));
       ( "to",
         match receipt.to_ with
         | None -> `Null
         | Some address -> `String (Address.to_hex address) );
       ( "cumulativeGasUsed",
         `String (Hex.encode_quantity receipt.cumulative_gas_used) );
       ("gasUsed", `String (Hex.encode_quantity receipt.gas_used));
       ( "effectiveGasPrice",
         match receipt.effective_gas_price with
         | None -> `Null
         | Some value -> `String (Hex.encode_quantity value) );
       ( "contractAddress",
         match receipt.contract_address with
         | None -> `Null
         | Some address -> `String (Address.to_hex address) );
       ("logs", `List (List.map Log.to_json receipt.logs));
       ("logsBloom", `String (Hex.encode receipt.logs_bloom));
     ]
    @ (match status_to_json receipt.status with
      | None -> []
      | Some status -> [ ("status", status) ])
    @ [
        ( "type",
          match receipt.type_ with
          | None -> `Null
          | Some value -> `String (Hex.encode_quantity value) );
        ( "root",
          match receipt.root with
          | None -> `Null
          | Some hash -> `String (Hash.to_hex hash) );
      ])

let succeeded receipt =
  match receipt.status with Success -> true | Failure | Unknown _ -> false

let equal_status left right =
  match (left, right) with
  | Success, Success | Failure, Failure -> true
  | Unknown left, Unknown right -> Z.equal left right
  | _ -> false

let equal left right =
  Hash.equal left.transaction_hash right.transaction_hash
  && Z.equal left.transaction_index right.transaction_index
  && Hash.equal left.block_hash right.block_hash
  && Z.equal left.block_number right.block_number
  && Address.equal left.from right.from
  && Option.equal Address.equal left.to_ right.to_
  && Z.equal left.cumulative_gas_used right.cumulative_gas_used
  && Z.equal left.gas_used right.gas_used
  && Option.equal Z.equal left.effective_gas_price right.effective_gas_price
  && Option.equal Address.equal left.contract_address right.contract_address
  && List.equal Log.equal left.logs right.logs
  && String.equal left.logs_bloom right.logs_bloom
  && equal_status left.status right.status
  && Option.equal Z.equal left.type_ right.type_
  && Option.equal Hash.equal left.root right.root

let pp ppf receipt =
  Format.fprintf ppf "receipt %s in block %s, status %s, %d log(s)"
    (Hash.to_hex receipt.transaction_hash)
    (Z.to_string receipt.block_number)
    (match receipt.status with
    | Success -> "success"
    | Failure -> "failure"
    | Unknown value -> "unknown " ^ Z.to_string value)
    (List.length receipt.logs)
