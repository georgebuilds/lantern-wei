module Envelope = Transaction

let ( let* ) = Result.bind

let optional_field decode path name json =
  match Json.member name json with
  | None | Some `Null -> Ok None
  | Some value -> (
      match decode (path ^ "." ^ name) value with
      | Ok value -> Ok (Some value)
      | Error _ as error -> error)

module Fee_history = struct
  type t = {
    oldest_block : Z.t;
    base_fee_per_gas : U256.t list;
    gas_used_ratio : float list;
    reward : U256.t list list option;
  }

  let of_json json =
    let* oldest_block =
      Json.field "feeHistory" "oldestBlock" Json.quantity json
    in
    let* base_fee_per_gas =
      Json.field_list "feeHistory" "baseFeePerGas"
        (Json.u256 "feeHistory.baseFeePerGas")
        json
    in
    let* gas_used_ratio =
      Json.field_list "feeHistory" "gasUsedRatio"
        (Json.float "feeHistory.gasUsedRatio")
        json
    in
    let* reward =
      match Json.member "reward" json with
      | None | Some `Null -> Ok None
      | Some value ->
          let* blocks =
            Json.list "feeHistory.reward"
              (Json.list "feeHistory.reward[]" (Json.u256 "feeHistory.reward"))
              value
          in
          Ok (Some blocks)
    in
    Ok { oldest_block; base_fee_per_gas; gas_used_ratio; reward }

  let to_json history =
    `Assoc
      [
        ("oldestBlock", `String (Hex.encode_quantity history.oldest_block));
        ( "baseFeePerGas",
          `List
            (List.map
               (fun fee -> `String (U256.to_hex fee))
               history.base_fee_per_gas) );
        ( "gasUsedRatio",
          `List (List.map (fun ratio -> `Float ratio) history.gas_used_ratio) );
        ( "reward",
          match history.reward with
          | None -> `Null
          | Some blocks ->
              `List
                (List.map
                   (fun rewards ->
                     `List
                       (List.map
                          (fun reward -> `String (U256.to_hex reward))
                          rewards))
                   blocks) );
      ]

  let equal left right =
    Z.equal left.oldest_block right.oldest_block
    && List.equal U256.equal left.base_fee_per_gas right.base_fee_per_gas
    && List.equal Float.equal left.gas_used_ratio right.gas_used_ratio
    && Option.equal
         (List.equal (List.equal U256.equal))
         left.reward right.reward

  let pp ppf history =
    Format.fprintf ppf "fee history from block %s, %d base fee(s), %d ratio(s)"
      (Z.to_string history.oldest_block)
      (List.length history.base_fee_per_gas)
      (List.length history.gas_used_ratio)
end

let access_of_json json =
  let* address = Json.field "accessList" "address" Json.address json in
  let* storage_keys =
    Json.field_list "accessList" "storageKeys"
      (fun value ->
        match value with
        | `String text -> (
            match Hash.of_hex text with
            | Ok hash -> Ok hash
            | Error error ->
                Error
                  (Format.asprintf "storage key is not a 32-byte hash: %a"
                     Hash.pp_error error))
        | _ -> Error "storage key must be a hash string")
      json
  in
  Ok ({ Transaction.address; storage_keys } : Envelope.access)

let access_to_json (access : Envelope.access) =
  `Assoc
    [
      ("address", `String (Address.to_hex access.address));
      ( "storageKeys",
        `List
          (List.map (fun key -> `String (Hash.to_hex key)) access.storage_keys)
      );
    ]

let authorization_of_json json =
  let* chain_id = Json.field "authorizationList" "chainId" Json.u256 json in
  let* address = Json.field "authorizationList" "address" Json.address json in
  let* nonce = Json.field "authorizationList" "nonce" Json.u256 json in
  let* r = Json.field "authorizationList" "r" Json.u256 json in
  let* s = Json.field "authorizationList" "s" Json.u256 json in
  let* y_parity = Json.field "authorizationList" "yParity" Json.quantity json in
  let parity =
    if Z.equal y_parity Z.zero then Ok Signature.Even
    else if Z.equal y_parity Z.one then Ok Signature.Odd
    else Error "authorizationList.yParity must be 0 or 1"
  in
  match parity with
  | Error reason -> Error reason
  | Ok parity -> (
      match Signature.of_r_s ~r ~s ~parity with
      | Ok signature when Signature.is_low_s signature ->
          Ok
            ({ Transaction.chain_id; address; nonce; signature }
              : Envelope.authorization)
      | Ok _ ->
          Error "authorizationList signature s must be low, as EIP-2 requires"
      | Error error ->
          Error
            (Format.asprintf "authorization signature is invalid: %a"
               Signature.pp_error error))

let authorization_to_json (authorization : Envelope.authorization) =
  let parity =
    match Signature.parity authorization.signature with
    | Signature.Even -> "0x0"
    | Signature.Odd -> "0x1"
  in
  `Assoc
    [
      ("chainId", `String (U256.to_hex authorization.chain_id));
      ("address", `String (Address.to_hex authorization.address));
      ("nonce", `String (U256.to_hex authorization.nonce));
      ("yParity", `String parity);
      ("r", `String (U256.to_hex (Signature.r authorization.signature)));
      ("s", `String (U256.to_hex (Signature.s authorization.signature)));
    ]

module Transaction = struct
  type t = {
    hash : Hash.t;
    nonce : Z.t;
    block_hash : Hash.t option;
    block_number : Z.t option;
    transaction_index : Z.t option;
    from : Address.t;
    to_ : Address.t option;
    value : U256.t;
    gas : Z.t;
    gas_price : Z.t option;
    max_fee_per_gas : Z.t option;
    max_priority_fee_per_gas : Z.t option;
    input : string;
    type_ : Z.t;
    chain_id : Z.t option;
    v : Z.t option;
    r : U256.t option;
    s : U256.t option;
    y_parity : Z.t option;
    access_list : Envelope.access list;
    max_fee_per_blob_gas : Z.t option;
    blob_versioned_hashes : Hash.t list;
    authorization_list : Envelope.authorization list;
  }

  let of_json json =
    let* hash = Json.field "transaction" "hash" Json.hash json in
    let* nonce = Json.field "transaction" "nonce" Json.quantity json in
    let* block_hash = optional_field Json.hash "transaction" "blockHash" json in
    let* block_number =
      optional_field Json.quantity "transaction" "blockNumber" json
    in
    let* transaction_index =
      optional_field Json.quantity "transaction" "transactionIndex" json
    in
    let* from = Json.field "transaction" "from" Json.address json in
    let* to_ = optional_field Json.address "transaction" "to" json in
    let* value = Json.field "transaction" "value" Json.u256 json in
    let* gas = Json.field "transaction" "gas" Json.quantity json in
    let* gas_price =
      optional_field Json.quantity "transaction" "gasPrice" json
    in
    let* max_fee_per_gas =
      optional_field Json.quantity "transaction" "maxFeePerGas" json
    in
    let* max_priority_fee_per_gas =
      optional_field Json.quantity "transaction" "maxPriorityFeePerGas" json
    in
    let* input =
      match Json.member "input" json with
      | Some value -> Json.data "transaction.input" value
      | None -> (
          match Json.member "data" json with
          | Some value -> Json.data "transaction.data" value
          | None -> Error "transaction.input is missing")
    in
    let* type_ =
      match Json.member "type" json with
      | None | Some `Null -> Ok Z.zero
      | Some value -> Json.quantity "transaction.type" value
    in
    let* chain_id = optional_field Json.quantity "transaction" "chainId" json in
    let* v = optional_field Json.quantity "transaction" "v" json in
    let* r = optional_field Json.u256 "transaction" "r" json in
    let* s = optional_field Json.u256 "transaction" "s" json in
    let* y_parity = optional_field Json.quantity "transaction" "yParity" json in
    let* access_list =
      match Json.member "accessList" json with
      | None | Some `Null -> Ok []
      | Some value -> Json.list "transaction.accessList" access_of_json value
    in
    let* max_fee_per_blob_gas =
      optional_field Json.quantity "transaction" "maxFeePerBlobGas" json
    in
    let* blob_versioned_hashes =
      match Json.member "blobVersionedHashes" json with
      | None | Some `Null -> Ok []
      | Some value ->
          Json.list "transaction.blobVersionedHashes"
            (Json.hash "blob versioned hash")
            value
    in
    let* authorization_list =
      match Json.member "authorizationList" json with
      | None | Some `Null -> Ok []
      | Some value ->
          Json.list "transaction.authorizationList" authorization_of_json value
    in
    Ok
      {
        hash;
        nonce;
        block_hash;
        block_number;
        transaction_index;
        from;
        to_;
        value;
        gas;
        gas_price;
        max_fee_per_gas;
        max_priority_fee_per_gas;
        input;
        type_;
        chain_id;
        v;
        r;
        s;
        y_parity;
        access_list;
        max_fee_per_blob_gas;
        blob_versioned_hashes;
        authorization_list;
      }

  let to_json transaction =
    `Assoc
      [
        ("hash", `String (Hash.to_hex transaction.hash));
        ("nonce", `String (Hex.encode_quantity transaction.nonce));
        ( "blockHash",
          match transaction.block_hash with
          | None -> `Null
          | Some hash -> `String (Hash.to_hex hash) );
        ( "blockNumber",
          match transaction.block_number with
          | None -> `Null
          | Some number -> `String (Hex.encode_quantity number) );
        ( "transactionIndex",
          match transaction.transaction_index with
          | None -> `Null
          | Some index -> `String (Hex.encode_quantity index) );
        ("from", `String (Address.to_hex transaction.from));
        ( "to",
          match transaction.to_ with
          | None -> `Null
          | Some address -> `String (Address.to_hex address) );
        ("value", `String (U256.to_hex transaction.value));
        ("gas", `String (Hex.encode_quantity transaction.gas));
        ( "gasPrice",
          match transaction.gas_price with
          | None -> `Null
          | Some price -> `String (Hex.encode_quantity price) );
        ( "maxFeePerGas",
          match transaction.max_fee_per_gas with
          | None -> `Null
          | Some price -> `String (Hex.encode_quantity price) );
        ( "maxPriorityFeePerGas",
          match transaction.max_priority_fee_per_gas with
          | None -> `Null
          | Some price -> `String (Hex.encode_quantity price) );
        ("input", `String (Hex.encode transaction.input));
        ("type", `String (Hex.encode_quantity transaction.type_));
        ( "chainId",
          match transaction.chain_id with
          | None -> `Null
          | Some chain_id -> `String (Hex.encode_quantity chain_id) );
        ( "v",
          match transaction.v with
          | None -> `Null
          | Some v -> `String (Hex.encode_quantity v) );
        ( "r",
          match transaction.r with
          | None -> `Null
          | Some r -> `String (U256.to_hex r) );
        ( "s",
          match transaction.s with
          | None -> `Null
          | Some s -> `String (U256.to_hex s) );
        ( "yParity",
          match transaction.y_parity with
          | None -> `Null
          | Some parity -> `String (Hex.encode_quantity parity) );
        ("accessList", `List (List.map access_to_json transaction.access_list));
        ( "maxFeePerBlobGas",
          match transaction.max_fee_per_blob_gas with
          | None -> `Null
          | Some fee -> `String (Hex.encode_quantity fee) );
        ( "blobVersionedHashes",
          `List
            (List.map
               (fun hash -> `String (Hash.to_hex hash))
               transaction.blob_versioned_hashes) );
        ( "authorizationList",
          `List (List.map authorization_to_json transaction.authorization_list)
        );
      ]

  let equal left right =
    Hash.equal left.hash right.hash
    && Z.equal left.nonce right.nonce
    && Option.equal Hash.equal left.block_hash right.block_hash
    && Option.equal Z.equal left.block_number right.block_number
    && Option.equal Z.equal left.transaction_index right.transaction_index
    && Address.equal left.from right.from
    && Option.equal Address.equal left.to_ right.to_
    && U256.equal left.value right.value
    && Z.equal left.gas right.gas
    && Option.equal Z.equal left.gas_price right.gas_price
    && Option.equal Z.equal left.max_fee_per_gas right.max_fee_per_gas
    && Option.equal Z.equal left.max_priority_fee_per_gas
         right.max_priority_fee_per_gas
    && String.equal left.input right.input
    && Z.equal left.type_ right.type_
    && Option.equal Z.equal left.chain_id right.chain_id
    && Option.equal Z.equal left.v right.v
    && Option.equal U256.equal left.r right.r
    && Option.equal U256.equal left.s right.s
    && Option.equal Z.equal left.y_parity right.y_parity
    && List.equal Envelope.equal_access left.access_list right.access_list
    && Option.equal Z.equal left.max_fee_per_blob_gas right.max_fee_per_blob_gas
    && List.equal Hash.equal left.blob_versioned_hashes
         right.blob_versioned_hashes
    && List.equal Envelope.equal_authorization left.authorization_list
         right.authorization_list

  let pp ppf transaction =
    Format.fprintf ppf "transaction %s, nonce %s, type %s"
      (Hash.to_hex transaction.hash)
      (Z.to_string transaction.nonce)
      (Z.to_string transaction.type_)
end

module Call = struct
  type t = {
    from : Address.t option;
    to_ : Address.t option;
    gas : Z.t option;
    gas_price : Z.t option;
    max_fee_per_gas : Z.t option;
    max_priority_fee_per_gas : Z.t option;
    value : U256.t option;
    data : string option;
    nonce : Z.t option;
    access_list : Envelope.access list;
    authorization_list : Envelope.authorization list;
    chain_id : Z.t option;
  }

  let make ?from ?to_ ?gas ?gas_price ?max_fee_per_gas ?max_priority_fee_per_gas
      ?value ?data ?nonce ?access_list ?authorization_list ?chain_id () =
    {
      from;
      to_;
      gas;
      gas_price;
      max_fee_per_gas;
      max_priority_fee_per_gas;
      value;
      data;
      nonce;
      access_list = Option.value access_list ~default:[];
      authorization_list = Option.value authorization_list ~default:[];
      chain_id;
    }

  let to_json call =
    let fields = ref [] in
    let add name value = fields := (name, value) :: !fields in
    (match call.from with
    | None -> ()
    | Some address -> add "from" (`String (Address.to_hex address)));
    (match call.to_ with
    | None -> ()
    | Some address -> add "to" (`String (Address.to_hex address)));
    (match call.gas with
    | None -> ()
    | Some value -> add "gas" (`String (Hex.encode_quantity value)));
    (match call.gas_price with
    | None -> ()
    | Some value -> add "gasPrice" (`String (Hex.encode_quantity value)));
    (match call.max_fee_per_gas with
    | None -> ()
    | Some value -> add "maxFeePerGas" (`String (Hex.encode_quantity value)));
    (match call.max_priority_fee_per_gas with
    | None -> ()
    | Some value ->
        add "maxPriorityFeePerGas" (`String (Hex.encode_quantity value)));
    (match call.value with
    | None -> ()
    | Some value -> add "value" (`String (U256.to_hex value)));
    (match call.data with
    | None -> ()
    | Some data -> add "data" (`String (Hex.encode data)));
    (match call.nonce with
    | None -> ()
    | Some value -> add "nonce" (`String (Hex.encode_quantity value)));
    (match call.access_list with
    | [] -> ()
    | access_list ->
        add "accessList" (`List (List.map access_to_json access_list)));
    (match call.authorization_list with
    | [] -> ()
    | authorization_list ->
        add "authorizationList"
          (`List (List.map authorization_to_json authorization_list)));
    (match call.chain_id with
    | None -> ()
    | Some value -> add "chainId" (`String (Hex.encode_quantity value)));
    `Assoc (List.rev !fields)

  let equal left right =
    Option.equal Address.equal left.from right.from
    && Option.equal Address.equal left.to_ right.to_
    && Option.equal Z.equal left.gas right.gas
    && Option.equal Z.equal left.gas_price right.gas_price
    && Option.equal Z.equal left.max_fee_per_gas right.max_fee_per_gas
    && Option.equal Z.equal left.max_priority_fee_per_gas
         right.max_priority_fee_per_gas
    && Option.equal U256.equal left.value right.value
    && Option.equal String.equal left.data right.data
    && Option.equal Z.equal left.nonce right.nonce
    && List.equal Envelope.equal_access left.access_list right.access_list
    && List.equal Envelope.equal_authorization left.authorization_list
         right.authorization_list
    && Option.equal Z.equal left.chain_id right.chain_id

  let pp ppf call =
    Format.fprintf ppf "call to %s%s"
      (match call.to_ with
      | None -> "contract creation"
      | Some address -> Address.to_hex address)
      (match call.data with
      | None -> ""
      | Some data -> Format.asprintf " with %d data bytes" (String.length data))
end

type _ request =
  | Chain_id : Z.t request
  | Block_number : Z.t request
  | Balance : { address : Address.t; block : Block.tag } -> U256.t request
  | Nonce : { address : Address.t; block : Block.tag } -> Z.t request
  | Gas_price : Z.t request
  | Fee_history : {
      block_count : Z.t;
      newest_block : Block.tag;
      reward_percentiles : float list;
    }
      -> Fee_history.t request
  | Call : { call : Call.t; block : Block.tag } -> string request
  | Estimate_gas : { call : Call.t; block : Block.tag option } -> Z.t request
  | Send_raw_transaction : string -> Hash.t request
  | Transaction_by_hash : Hash.t -> Transaction.t option request
  | Receipt_by_hash : Hash.t -> Receipt.t option request
  | Logs : Log.filter -> Log.t list request
  | Subscribe : Subscription.kind -> string request
  | Unsubscribe : string -> bool request
  | Block_by_number : { number : Block.tag } -> Block.t option request
  | Block_by_hash : { hash : Hash.t } -> Block.t option request

module State_block = struct
  type t =
    | Tag of Block.tag
    | Hash of { hash : Hash.t; require_canonical : bool option }

  let by_hash ?require_canonical hash = Hash { hash; require_canonical }
end

type _ state_read =
  | Read_call : Call.t -> string state_read
  | Read_balance : Address.t -> U256.t state_read
  | Read_nonce : Address.t -> Z.t state_read
  | Read_code : Address.t -> string state_read
  | Read_storage : { address : Address.t; slot : U256.t } -> U256.t state_read

let method_ : type a. a request -> string = function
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

let address_json address = `String (Address.to_hex address)
let hash_json hash = `String (Hash.to_hex hash)
let quantity_json value = `String (Hex.encode_quantity value)
let tag_json tag = `String (Block.encode_tag tag)

let state_block_json = function
  | State_block.Tag tag -> tag_json tag
  | State_block.Hash { hash; require_canonical } ->
      let flags =
        match require_canonical with
        | None -> []
        | Some flag -> [ ("requireCanonical", `Bool flag) ]
      in
      `Assoc (("blockHash", hash_json hash) :: flags)

let state_method : type a. a state_read -> string = function
  | Read_call _ -> "eth_call"
  | Read_balance _ -> "eth_getBalance"
  | Read_nonce _ -> "eth_getTransactionCount"
  | Read_code _ -> "eth_getCode"
  | Read_storage _ -> "eth_getStorageAt"

let state_params : type a.
    block:State_block.t -> a state_read -> Yojson.Safe.t list =
 fun ~block query ->
  let block = state_block_json block in
  match query with
  | Read_call call -> [ Call.to_json call; block ]
  | Read_balance address -> [ address_json address; block ]
  | Read_nonce address -> [ address_json address; block ]
  | Read_code address -> [ address_json address; block ]
  | Read_storage { address; slot } ->
      [ address_json address; `String (U256.to_hex slot); block ]

let params : type a. a request -> Yojson.Safe.t list = function
  | Chain_id | Block_number | Gas_price -> []
  | Balance { address; block } -> [ address_json address; tag_json block ]
  | Nonce { address; block } -> [ address_json address; tag_json block ]
  | Fee_history { block_count; newest_block; reward_percentiles } ->
      [
        quantity_json block_count;
        tag_json newest_block;
        `List
          (List.map (fun percentile -> `Float percentile) reward_percentiles);
      ]
  | Call { call; block } -> [ Call.to_json call; tag_json block ]
  | Estimate_gas { call; block } -> (
      match block with
      | None -> [ Call.to_json call ]
      | Some block -> [ Call.to_json call; tag_json block ])
  | Send_raw_transaction raw -> [ `String (Hex.encode raw) ]
  | Transaction_by_hash hash -> [ hash_json hash ]
  | Receipt_by_hash hash -> [ hash_json hash ]
  | Logs filter -> [ Log.filter_to_json filter ]
  | Subscribe kind -> Subscription.params kind
  | Unsubscribe id -> [ `String id ]
  | Block_by_number { number } -> [ tag_json number; `Bool false ]
  | Block_by_hash { hash } -> [ hash_json hash; `Bool false ]

let encode_envelope ~id ~method_ params =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", `Int id);
      ("method", `String method_);
      ("params", `List params);
    ]

let encode ~id request =
  encode_envelope ~id ~method_:(method_ request) (params request)

let encode_state ~id ~block query =
  encode_envelope ~id ~method_:(state_method query) (state_params ~block query)

let decode_error method_ reason = Error (Error.Decode { method_; reason })

let lift method_ = function
  | Ok value -> Ok value
  | Error reason -> decode_error method_ reason

let is_hex_char = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let subscription_id path = function
  | `String id
    when String.length id > 2
         && Char.equal id.[0] '0'
         && Char.equal id.[1] 'x'
         && String.for_all is_hex_char (String.sub id 2 (String.length id - 2))
    ->
      Ok id
  | _ -> Error (path ^ " must be a 0x-prefixed hexadecimal string")

let decode : type a. a request -> Yojson.Safe.t -> (a, Error.t) result =
 fun request json ->
  let method_ = method_ request in
  match request with
  | Chain_id -> lift method_ (Json.quantity "result" json)
  | Block_number -> lift method_ (Json.quantity "result" json)
  | Balance _ -> lift method_ (Json.u256 "result" json)
  | Nonce _ -> lift method_ (Json.quantity "result" json)
  | Gas_price -> lift method_ (Json.quantity "result" json)
  | Fee_history _ -> lift method_ (Fee_history.of_json json)
  | Call _ -> lift method_ (Json.data "result" json)
  | Estimate_gas _ -> lift method_ (Json.quantity "result" json)
  | Send_raw_transaction _ -> lift method_ (Json.hash "result" json)
  | Transaction_by_hash _ -> lift method_ (Json.option Transaction.of_json json)
  | Receipt_by_hash _ -> lift method_ (Json.option Receipt.of_json json)
  | Logs _ -> lift method_ (Json.list "result" Log.of_json json)
  | Subscribe _ -> lift method_ (subscription_id "result" json)
  | Unsubscribe _ -> lift method_ (Json.bool "result" json)
  | Block_by_number _ -> lift method_ (Json.option Block.of_json json)
  | Block_by_hash _ -> lift method_ (Json.option Block.of_json json)

let storage_word = function
  | `String text
    when String.length text = 66 && String.starts_with ~prefix:"0x" text ->
      let* bytes = Json.data "result" (`String text) in
      Result.map_error
        (fun _ -> "result must be 32 bytes")
        (U256.of_be_bytes bytes)
  | _ -> Error "result must be 0x-prefixed DATA of exactly 32 bytes"

let decode_state : type a. a state_read -> Yojson.Safe.t -> (a, Error.t) result
    =
 fun query json ->
  let method_ = state_method query in
  match query with
  | Read_call _ -> lift method_ (Json.data "result" json)
  | Read_code _ -> lift method_ (Json.data "result" json)
  | Read_balance _ -> lift method_ (Json.u256 "result" json)
  | Read_nonce _ -> lift method_ (Json.quantity "result" json)
  | Read_storage _ -> lift method_ (storage_word json)

type revert_policy = Any_code | Code_3 | No_revert

let classify_revert policy ~code data =
  match data with
  | Some text when policy = Any_code || (policy = Code_3 && code = 3) -> (
      match Hex.decode text with
      | Ok bytes -> Some (Abi.decode_revert bytes)
      | Error _ -> None)
  | _ -> None

let data_of_error_data = function
  | `String text -> Some text
  | `Assoc fields -> (
      match List.assoc_opt "data" fields with
      | Some (`String text) -> Some text
      | _ -> None)
  | _ -> None

let rpc_error_of_json ~method_ ~revert_policy = function
  | `Assoc fields -> (
      let code =
        match List.assoc_opt "code" fields with
        | Some (`Int code) -> code
        | Some (`Intlit text) -> (
            match int_of_string_opt text with Some code -> code | None -> 0)
        | _ -> 0
      in
      let message =
        match List.assoc_opt "message" fields with
        | Some (`String message) -> message
        | _ -> ""
      in
      let data =
        match List.assoc_opt "data" fields with
        | Some value -> data_of_error_data value
        | None -> None
      in
      match classify_revert revert_policy ~code data with
      | Some revert -> Error (Error.Reverted revert)
      | None -> Error (Error.Rpc { code; message; data }))
  | _ ->
      Error
        (Error.Decode { method_; reason = "the error member is not an object" })

let decode_envelope ~id ~method_ ~revert_policy decode_result json =
  match json with
  | `Assoc fields -> (
      let jsonrpc =
        match List.assoc_opt "jsonrpc" fields with
        | None | Some (`String "2.0") -> Ok ()
        | Some value ->
            Error
              (Error.Decode
                 {
                   method_;
                   reason =
                     Format.asprintf "unexpected jsonrpc member: %s"
                       (Yojson.Safe.to_string value);
                 })
      in
      match jsonrpc with
      | Error _ as error -> error
      | Ok () -> (
          let id_matches =
            match List.assoc_opt "id" fields with
            | Some (`Int value) -> value = id
            | Some (`String value) -> value = string_of_int id
            | _ -> false
          in
          if not id_matches then
            Error
              (Error.Decode
                 {
                   method_;
                   reason = "the response id does not match the request id";
                 })
          else
            match List.assoc_opt "error" fields with
            | Some `Null | None -> (
                match List.assoc_opt "result" fields with
                | Some result -> decode_result result
                | None ->
                    Error
                      (Error.Decode
                         { method_; reason = "the response has no result" }))
            | Some error -> rpc_error_of_json ~method_ ~revert_policy error))
  | _ ->
      Error
        (Error.Decode { method_; reason = "the response is not a JSON object" })

let decode_response : type a.
    id:int -> a request -> Yojson.Safe.t -> (a, Error.t) result =
 fun ~id request json ->
  let revert_policy =
    match request with Call _ | Estimate_gas _ -> Any_code | _ -> No_revert
  in
  decode_envelope ~id ~method_:(method_ request) ~revert_policy (decode request)
    json

let decode_state_response : type a.
    id:int ->
    block:State_block.t ->
    a state_read ->
    Yojson.Safe.t ->
    (a, Error.t) result =
 fun ~id ~block query json ->
  let revert_policy =
    match (query, block) with
    | Read_call _, State_block.Tag _ -> Any_code
    | Read_call _, State_block.Hash _ -> Code_3
    | _ -> No_revert
  in
  decode_envelope ~id ~method_:(state_method query) ~revert_policy
    (decode_state query) json

let at_block : type a. Block.tag -> a request -> a request =
 fun tag request ->
  match request with
  | Balance { address; _ } -> Balance { address; block = tag }
  | Nonce { address; _ } -> Nonce { address; block = tag }
  | Call { call; _ } -> Call { call; block = tag }
  | Estimate_gas { call; _ } -> Estimate_gas { call; block = Some tag }
  | Chain_id -> Chain_id
  | Block_number -> Block_number
  | Gas_price -> Gas_price
  | Fee_history record -> Fee_history record
  | Send_raw_transaction raw -> Send_raw_transaction raw
  | Transaction_by_hash hash -> Transaction_by_hash hash
  | Receipt_by_hash hash -> Receipt_by_hash hash
  | Logs filter -> Logs filter
  | Subscribe kind -> Subscribe kind
  | Unsubscribe id -> Unsubscribe id
  | Block_by_number record -> Block_by_number record
  | Block_by_hash record -> Block_by_hash record

(* CI fixture for a mixed source and prose change. *)
