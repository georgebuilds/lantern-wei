let address =
  match Address.of_string "0xcA11bde05977b3631167028862bE2a173976CA11" with
  | Ok address -> address
  | Error _ -> invalid_arg "Multicall.address: invalid built-in constant"

let aggregate3_params = Abi.[ Array (tuple3 Abi.address Abi.bool Abi.bytes) ]

let aggregate3_value_params =
  Abi.[ Array (tuple4 Abi.address Abi.bool Abi.uint256 Abi.bytes) ]

let aggregate3_selector = Abi.selector "aggregate3" aggregate3_params

let aggregate3_value_selector =
  Abi.selector "aggregate3Value" aggregate3_value_params

let aggregate3_selector_hex = Hex.encode aggregate3_selector
let aggregate3_value_selector_hex = Hex.encode aggregate3_value_selector

type _ call =
  | Call : {
      target : Address.t;
      allow_failure : bool;
      value : U256.t option;
      result : 'r Abi.ty;
      encoded : (string, Abi.error) result;
    }
      -> 'r call

type _ t =
  | Pure : 'a -> 'a t
  | Map : 'a t * ('a -> 'b) -> 'b t
  | Both : 'a t * 'b t -> ('a * 'b) t
  | Leaf : 'a call -> 'a t

type call_info = {
  target : Address.t;
  allow_failure : bool;
  value : U256.t option;
  calldata : string;
}

type failure = {
  index : int;
  target : Address.t;
  return_data : string;
  revert : Error.revert;
}

type error =
  | Encode of { index : int; target : Address.t; error : Abi.error }
  | Batch_encode of Abi.error
  | Call_failed of failure
  | Decode of { index : int; target : Address.t; reason : string }
  | Wrong_result_count of { expected : int; actual : int }
  | Value_overflow

let ( let* ) = Result.bind

let call ?(allow_failure = true) ?value ~target ~name ~returns params apply =
  let selector = Abi.selector name params in
  let encoded = apply (Abi.encode_call ~selector params) in
  Leaf (Call { target; allow_failure; value; result = returns; encoded })

let pure value = Pure value
let map f tree = Map (tree, f)
let both left right = Both (left, right)
let ( let+ ) tree f = Map (tree, f)
let ( and+ ) left right = Both (left, right)

let rec leaves : type a. a t -> int = function
  | Pure _ -> 0
  | Map (tree, _) -> leaves tree
  | Both (left, right) -> leaves left + leaves right
  | Leaf _ -> 1

let rec collect : type a.
    a t -> int -> call_info list -> (call_info list, error) result =
 fun tree index acc ->
  match tree with
  | Pure _ -> Ok acc
  | Map (tree, _) -> collect tree index acc
  | Both (left, right) ->
      let* acc = collect left index acc in
      collect right (index + leaves left) acc
  | Leaf (Call call) -> (
      match call.encoded with
      | Error error -> Error (Encode { index; target = call.target; error })
      | Ok calldata ->
          let info =
            {
              target = call.target;
              allow_failure = call.allow_failure;
              value = call.value;
              calldata;
            }
          in
          Ok (info :: acc))

let calls tree =
  match collect tree 0 [] with
  | Ok calls -> Ok (List.rev calls)
  | Error _ as error -> error

let uses_value calls =
  List.exists (fun (call : call_info) -> Option.is_some call.value) calls

let total_value tree =
  match calls tree with
  | Error _ as error -> error
  | Ok calls ->
      let rec sum acc = function
        | [] -> Ok acc
        | call :: rest -> (
            match call.value with
            | None -> sum acc rest
            | Some value -> (
                try sum (U256.add acc value) rest
                with U256.Overflow -> Error Value_overflow))
      in
      sum U256.zero calls

let calldata tree =
  match calls tree with
  | Error _ as error -> error
  | Ok calls -> (
      if uses_value calls then
        let args =
          List.map
            (fun (call : call_info) ->
              ( call.target,
                call.allow_failure,
                Option.value call.value ~default:U256.zero,
                call.calldata ))
            calls
        in
        match
          Abi.encode_call ~selector:aggregate3_value_selector
            aggregate3_value_params args
        with
        | Ok calldata -> Ok calldata
        | Error error -> Error (Batch_encode error)
      else
        let args =
          List.map
            (fun (call : call_info) ->
              (call.target, call.allow_failure, call.calldata))
            calls
        in
        match
          Abi.encode_call ~selector:aggregate3_selector aggregate3_params args
        with
        | Ok calldata -> Ok calldata
        | Error error -> Error (Batch_encode error))

let outcomes_payload = Abi.Array (Abi.tuple2 Abi.bool Abi.bytes)

let outcomes tree return_data =
  match Abi.decode outcomes_payload return_data with
  | Error error ->
      Error
        (Decode
           {
             index = -1;
             target = address;
             reason =
               Format.asprintf "the aggregate response did not decode: %a"
                 Abi.pp_error error;
           })
  | Ok outcomes ->
      let expected = leaves tree and actual = List.length outcomes in
      if expected <> actual then Error (Wrong_result_count { expected; actual })
      else Ok outcomes

let rec decode_tree : type a.
    a t ->
    int ->
    (bool * string) list ->
    (a * (bool * string) list * int, error) result =
 fun tree index outcomes ->
  match tree with
  | Pure value -> Ok (value, outcomes, index)
  | Map (tree, f) ->
      let* value, outcomes, index = decode_tree tree index outcomes in
      Ok (f value, outcomes, index)
  | Both (left, right) ->
      let* left_value, outcomes, index = decode_tree left index outcomes in
      let* right_value, outcomes, index = decode_tree right index outcomes in
      Ok ((left_value, right_value), outcomes, index)
  | Leaf (Call call) -> (
      match outcomes with
      | [] ->
          Error (Wrong_result_count { expected = index + 1; actual = index })
      | (success, return_data) :: rest -> (
          if not success then
            Error
              (Call_failed
                 {
                   index;
                   target = call.target;
                   return_data;
                   revert = Abi.decode_revert return_data;
                 })
          else
            match Abi.decode call.result return_data with
            | Ok value -> Ok (value, rest, index + 1)
            | Error error ->
                Error
                  (Decode
                     {
                       index;
                       target = call.target;
                       reason = Format.asprintf "%a" Abi.pp_error error;
                     })))

let decode tree return_data =
  match outcomes tree return_data with
  | Error _ as error -> error
  | Ok outcomes -> (
      match decode_tree tree 0 outcomes with
      | Ok (value, [], _) -> Ok value
      | Ok (_, rest, _) ->
          Error
            (Decode
               {
                 index = -1;
                 target = address;
                 reason =
                   Format.asprintf "%d result(s) were not consumed"
                     (List.length rest);
               })
      | Error _ as error -> error)

let pp_error ppf = function
  | Encode { index; target; error } ->
      Format.fprintf ppf "call %d to %s could not be encoded: %a" index
        (Address.to_hex target) Abi.pp_error error
  | Batch_encode error ->
      Format.fprintf ppf "the aggregate wrapper could not be encoded: %a"
        Abi.pp_error error
  | Call_failed failure ->
      Format.fprintf ppf "call %d to %s failed: %a" failure.index
        (Address.to_hex failure.target)
        Abi.pp_revert failure.revert
  | Decode { index; target; reason } ->
      Format.fprintf ppf "call %d to %s did not decode: %s" index
        (Address.to_hex target) reason
  | Wrong_result_count { expected; actual } ->
      Format.fprintf ppf "expected %d results, got %d" expected actual
  | Value_overflow ->
      Format.pp_print_string ppf "the total value overflows 256 bits"
