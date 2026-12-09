type error =
  | Wrong_topic_count of { expected : int; actual : int }
  | Wrong_topic of { index : int; expected : Hash.t; actual : Hash.t }
  | Missing_topic of int
  | Decode_topic of { index : int; error : Abi.error }
  | Decode_data of Abi.error
  | Unexpected_data of int
  | Not_a_value_type

let pp_error formatter = function
  | Wrong_topic_count { expected; actual } ->
      Format.fprintf formatter "expected %d log topics, got %d" expected actual
  | Wrong_topic { index; expected; actual } ->
      Format.fprintf formatter "log topic %d is %a, expected %a" index Hash.pp
        actual Hash.pp expected
  | Missing_topic index ->
      Format.fprintf formatter "log topic %d is missing" index
  | Decode_topic { index; error } ->
      Format.fprintf formatter "log topic %d does not decode: %a" index
        Abi.pp_error error
  | Decode_data error ->
      Format.fprintf formatter "log data does not decode: %a" Abi.pp_error error
  | Unexpected_data length ->
      Format.fprintf formatter
        "an event without non-indexed parameters carries %d data bytes" length
  | Not_a_value_type ->
      Format.pp_print_string formatter
        "an indexed value decoder requires a value type"

let check_count ~expected topics =
  let actual = List.length topics in
  if actual = expected then Ok ()
  else Error (Wrong_topic_count { expected; actual })

let indexed_topics ?topic ~indexed log =
  let expected = if topic = None then indexed else indexed + 1 in
  match check_count ~expected (log : Log.t).topics with
  | Error _ as error -> error
  | Ok () -> (
      match topic with
      | None -> Ok (log : Log.t).topics
      | Some expected_topic -> (
          match (log : Log.t).topics with
          | [] -> Error (Missing_topic 0)
          | actual :: rest ->
              if Hash.equal expected_topic actual then Ok rest
              else
                Error
                  (Wrong_topic { index = 0; expected = expected_topic; actual })
          ))

let all_topics ~indexed log =
  match check_count ~expected:indexed (log : Log.t).topics with
  | Error _ as error -> error
  | Ok () -> Ok (log : Log.t).topics

let indexed_hash ~index topics =
  match List.nth_opt topics index with
  | Some hash -> Ok hash
  | None -> Error (Missing_topic index)

let indexed_value : type a.
    a Abi.ty -> index:int -> Hash.t list -> (a, error) result =
 fun ty ~index topics ->
  if not (Abi.is_value_type ty) then Error Not_a_value_type
  else
    match List.nth_opt topics index with
    | None -> Error (Missing_topic index)
    | Some topic -> (
        match Abi.decode ty (Hash.to_bytes topic) with
        | Ok _ as value -> value
        | Error error -> Error (Decode_topic { index; error }))

let decode_data ty data =
  match Abi.decode ty data with
  | Ok _ as value -> value
  | Error error -> Error (Decode_data error)

let decode_data_tuple ty data =
  match Abi.decode_tuple ty data with
  | Ok _ as value -> value
  | Error error -> Error (Decode_data error)

let check_empty_data = function
  | "" -> Ok ()
  | data -> Error (Unexpected_data (String.length data))

let filter_topics ?topic positions =
  let rec trim = function
    | [] -> []
    | (Some _ as value) :: rest -> value :: trim rest
    | None :: rest -> (
        match trim rest with [] -> [] | trimmed -> None :: trimmed)
  in
  let positions = trim positions in
  let topic = match topic with Some hash -> [ Log.One hash ] | None -> [] in
  topic
  @ List.map
      (function None -> Log.Any | Some hashes -> Log.Any_of hashes)
      positions

let indexed_filter : type a. a Abi.ty -> a -> Hash.t =
 fun ty value ->
  if not (Abi.is_value_type ty) then
    invalid_arg "Wei.Event.indexed_filter: reference types use a topic hash"
  else
    match Abi.indexed_topic ty value with
    | Ok hash -> hash
    | Error error ->
        invalid_arg
          (Format.asprintf
             "Wei.Event.indexed_filter: the value does not fit its type: %a"
             Abi.pp_error error)
