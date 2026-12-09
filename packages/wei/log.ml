type t = {
  address : Address.t;
  topics : Hash.t list;
  data : string;
  block_number : Z.t;
  block_hash : Hash.t;
  transaction_hash : Hash.t;
  transaction_index : Z.t;
  log_index : Z.t;
  removed : bool;
}

type topic = Any | One of Hash.t | Any_of of Hash.t list

type filter = {
  from_block : Block.tag option;
  to_block : Block.tag option;
  address : Address.t list;
  topics : topic list;
  block_hash : Hash.t option;
}

type change = Added of t | Removed of t

let filter ?from_block ?to_block ?address ?topics ?block_hash () =
  {
    from_block;
    to_block;
    address = Option.value address ~default:[];
    topics = Option.value topics ~default:[];
    block_hash;
  }

let topic_of_hash hash = One hash
let ( let* ) = Result.bind

let decode_topic = function
  | `Null -> Ok Any
  | `String text -> (
      match Hash.of_hex text with
      | Ok hash -> Ok (One hash)
      | Error error ->
          Error
            (Format.asprintf "topic is not a 32-byte hash: %a" Hash.pp_error
               error))
  | `List values ->
      let rec loop index acc = function
        | [] -> Ok (Any_of (List.rev acc))
        | value :: rest -> (
            match value with
            | `String text -> (
                match Hash.of_hex text with
                | Ok hash -> loop (index + 1) (hash :: acc) rest
                | Error error ->
                    Error
                      (Format.asprintf "topic[%d] is not a 32-byte hash: %a"
                         index Hash.pp_error error))
            | _ ->
                Error (Format.asprintf "topic[%d] must be a hash string" index))
      in
      loop 0 [] values
  | _ -> Error "topic must be null, a hash string, or an array of hash strings"

let encode_topic = function
  | Any -> `Null
  | One hash -> `String (Hash.to_hex hash)
  | Any_of hashes ->
      `List (List.map (fun hash -> `String (Hash.to_hex hash)) hashes)

let filter_to_json filter =
  let fields = ref [] in
  let add name value = fields := (name, value) :: !fields in
  (match filter.from_block with
  | None -> ()
  | Some tag -> add "fromBlock" (`String (Block.encode_tag tag)));
  (match filter.to_block with
  | None -> ()
  | Some tag -> add "toBlock" (`String (Block.encode_tag tag)));
  (match filter.address with
  | [] -> ()
  | addresses ->
      add "address"
        (`List
           (List.map
              (fun address -> `String (Address.to_hex address))
              addresses)));
  (match filter.topics with
  | [] -> ()
  | topics -> add "topics" (`List (List.map encode_topic topics)));
  (match filter.block_hash with
  | None -> ()
  | Some hash -> add "blockHash" (`String (Hash.to_hex hash)));
  `Assoc (List.rev !fields)

let field_quantity path name json = Json.field path name Json.quantity json
let field_hash path name json = Json.field path name Json.hash json
let field_address path name json = Json.field path name Json.address json
let field_data path name json = Json.field path name Json.data json

let of_json json =
  let* address = field_address "log" "address" json in
  let* topics =
    Json.field_list "log" "topics"
      (fun value ->
        match value with
        | `String text -> (
            match Hash.of_hex text with
            | Ok hash -> Ok hash
            | Error error ->
                Error
                  (Format.asprintf "topic is not a 32-byte hash: %a"
                     Hash.pp_error error))
        | _ -> Error "topic must be a hash string")
      json
  in
  let* data = field_data "log" "data" json in
  let* block_number = field_quantity "log" "blockNumber" json in
  let* block_hash = field_hash "log" "blockHash" json in
  let* transaction_hash = field_hash "log" "transactionHash" json in
  let* transaction_index = field_quantity "log" "transactionIndex" json in
  let* log_index = field_quantity "log" "logIndex" json in
  let* removed =
    match Json.member "removed" json with
    | None | Some `Null -> Ok false
    | Some value -> Json.bool "log.removed" value
  in
  Ok
    {
      address;
      topics;
      data;
      block_number;
      block_hash;
      transaction_hash;
      transaction_index;
      log_index;
      removed;
    }

let to_json (log : t) =
  `Assoc
    [
      ("address", `String (Address.to_hex log.address));
      ( "topics",
        `List (List.map (fun hash -> `String (Hash.to_hex hash)) log.topics) );
      ("data", `String (Hex.encode log.data));
      ("blockNumber", `String (Hex.encode_quantity log.block_number));
      ("blockHash", `String (Hash.to_hex log.block_hash));
      ("transactionHash", `String (Hash.to_hex log.transaction_hash));
      ("transactionIndex", `String (Hex.encode_quantity log.transaction_index));
      ("logIndex", `String (Hex.encode_quantity log.log_index));
      ("removed", `Bool log.removed);
    ]

let equal (left : t) (right : t) =
  Address.equal left.address right.address
  && List.equal Hash.equal left.topics right.topics
  && String.equal left.data right.data
  && Z.equal left.block_number right.block_number
  && Hash.equal left.block_hash right.block_hash
  && Hash.equal left.transaction_hash right.transaction_hash
  && Z.equal left.transaction_index right.transaction_index
  && Z.equal left.log_index right.log_index
  && Bool.equal left.removed right.removed

let equal_topic left right =
  match (left, right) with
  | Any, Any -> true
  | One left, One right -> Hash.equal left right
  | Any_of left, Any_of right -> List.equal Hash.equal left right
  | _ -> false

let equal_filter left right =
  Option.equal Block.equal_tag left.from_block right.from_block
  && Option.equal Block.equal_tag left.to_block right.to_block
  && List.equal Address.equal left.address right.address
  && List.equal equal_topic left.topics right.topics
  && Option.equal Hash.equal left.block_hash right.block_hash

let equal_change left right =
  match (left, right) with
  | Added left, Added right | Removed left, Removed right -> equal left right
  | _ -> false

let pp ppf log =
  Format.fprintf ppf "log %s in block %s at index %s"
    (Hash.to_hex log.transaction_hash)
    (Z.to_string log.block_number)
    (Z.to_string log.log_index)

let pp_topic ppf = function
  | Any -> Format.pp_print_string ppf "any"
  | One hash -> Format.pp_print_string ppf (Hash.to_hex hash)
  | Any_of hashes ->
      Format.pp_print_string ppf "[";
      List.iter (fun hash -> Format.fprintf ppf "%s " (Hash.to_hex hash)) hashes;
      Format.pp_print_string ppf "]"

let pp_filter ppf filter =
  Format.fprintf ppf "logs from ";
  (match filter.from_block with
  | None -> Format.pp_print_string ppf "any"
  | Some tag -> Block.pp_tag ppf tag);
  Format.pp_print_string ppf " to ";
  (match filter.to_block with
  | None -> Format.pp_print_string ppf "any"
  | Some tag -> Block.pp_tag ppf tag);
  Format.fprintf ppf ", %d address(es)" (List.length filter.address);
  match filter.topics with
  | [] -> ()
  | topics ->
      Format.pp_print_string ppf ", topics [";
      List.iteri
        (fun index topic ->
          if index > 0 then Format.pp_print_string ppf "; ";
          pp_topic ppf topic)
        topics;
      Format.pp_print_string ppf "]"

let pp_change ppf = function
  | Added log -> Format.fprintf ppf "added %a" pp log
  | Removed log -> Format.fprintf ppf "removed %a" pp log
