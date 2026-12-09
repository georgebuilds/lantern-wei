type kind = New_heads | Logs of Log.filter

let name = function New_heads -> "newHeads" | Logs _ -> "logs"

let params = function
  | New_heads -> [ `String "newHeads" ]
  | Logs filter ->
      let filter =
        {
          filter with
          Log.from_block = None;
          to_block = None;
          block_hash = None;
        }
      in
      [ `String "logs"; Log.filter_to_json filter ]

type event = Header of Block.header | Log of Log.t
type notification = { subscription : string; event : event }

let ( let* ) = Result.bind
let member = Json.member

let notification_of_json kind json =
  let* () =
    match member "jsonrpc" json with
    | None | Some (`String "2.0") -> Ok ()
    | Some _ -> Error "jsonrpc must be 2.0"
  in
  let* () =
    match member "method" json with
    | Some (`String "eth_subscription") -> Ok ()
    | _ -> Error "method must be eth_subscription"
  in
  let* params =
    match member "params" json with
    | Some (`Assoc fields) -> Ok (`Assoc fields)
    | _ -> Error "params must be an object"
  in
  let* subscription =
    Json.field "notification" "subscription" Json.string params
  in
  if String.equal subscription "" then Error "subscription must not be empty"
  else
    let* result =
      match member "result" params with
      | Some result -> Ok result
      | None -> Error "result is missing"
    in
    let* event =
      match kind with
      | New_heads -> (
          match Block.header_of_json result with
          | Ok header -> Ok (Header header)
          | Error reason -> Error ("newHeads result: " ^ reason))
      | Logs _ -> (
          match Log.of_json result with
          | Ok log -> Ok (Log log)
          | Error reason -> Error ("logs result: " ^ reason))
    in
    Ok { subscription; event }
