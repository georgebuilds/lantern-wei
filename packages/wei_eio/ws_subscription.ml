open Wei

type backoff = {
  initial_delay_s : float;
  max_delay_s : float;
  jitter_s : float;
}

let default_backoff =
  { initial_delay_s = 0.5; max_delay_s = 30.0; jitter_s = 0.25 }

let check_backoff backoff =
  if backoff.initial_delay_s <= 0. then
    invalid_arg "Watch.websocket: initial_delay_s must be positive";
  if backoff.max_delay_s < backoff.initial_delay_s then
    invalid_arg "Watch.websocket: max_delay_s must not be below initial_delay_s";
  if backoff.jitter_s < 0. then
    invalid_arg "Watch.websocket: jitter_s must not be negative"

type websocket = {
  connect : sw:Eio.Switch.t -> (Wei_eio_ws.Ws.t, Wei_eio_ws.Ws.error) result;
  backoff : backoff;
}

let websocket ~net ~clock ?https ?headers ?timeout_s ?max_message_bytes
    ?(backoff = default_backoff) uri =
  check_backoff backoff;
  (match max_message_bytes with
  | Some limit when limit <= 0 ->
      invalid_arg "Watch.websocket: max_message_bytes must be positive"
  | _ -> ());
  Wei_eio_ws.Ws.validate_uri uri;
  {
    connect =
      (fun ~sw ->
        Wei_eio_ws.Ws.connect ~sw ~net ~clock ?https ?headers ?timeout_s
          ?max_message_bytes uri);
    backoff;
  }

let jitter_fraction ~name ~attempt =
  float_of_int (Hashtbl.hash (name, attempt) land 0xFFFF) /. 65535.0

let delay backoff ~name ~attempt =
  let exponential =
    backoff.initial_delay_s *. (2. ** float_of_int (attempt - 1))
  in
  let exponential = Float.min exponential backoff.max_delay_s in
  exponential +. (jitter_fraction ~name ~attempt *. backoff.jitter_s)

let json text =
  match Yojson.Safe.from_string text with
  | json -> Some json
  | exception Yojson.Json_error _ -> None

let is_response_for id json =
  match json with
  | `Assoc fields -> (
      match List.assoc_opt "id" fields with
      | Some (`Int value) -> value = id
      | Some (`String value) -> String.equal value (string_of_int id)
      | _ -> false)
  | _ -> false

let subscribe_request kind =
  Rpc.encode ~id:1 (Rpc.Subscribe kind) |> Yojson.Safe.to_string

let unsubscribe_request subscription_id =
  Rpc.encode ~id:2 (Rpc.Unsubscribe subscription_id) |> Yojson.Safe.to_string

let await_subscription connection kind ~notify =
  match Wei_eio_ws.Ws.send_text connection (subscribe_request kind) with
  | Error _ as error -> error
  | Ok () ->
      let rec loop () =
        match Wei_eio_ws.Ws.recv connection with
        | Error _ as error -> error
        | Ok (Wei_eio_ws.Ws.Close _) ->
            Error
              (Wei_eio_ws.Ws.Closed "the connection closed before subscribing")
        | Ok (Wei_eio_ws.Ws.Ping _ | Wei_eio_ws.Ws.Pong _) -> loop ()
        | Ok (Wei_eio_ws.Ws.Text text | Wei_eio_ws.Ws.Binary text) -> (
            match json text with
            | None -> loop ()
            | Some json -> (
                if is_response_for 1 json then
                  match Rpc.decode_response ~id:1 (Rpc.Subscribe kind) json with
                  | Ok subscription_id -> Ok subscription_id
                  | Error error ->
                      Error
                        (Wei_eio_ws.Ws.Protocol_error
                           (Format.asprintf "%a" Wei.Error.pp error))
                else
                  match Subscription.notification_of_json kind json with
                  | Ok _ ->
                      notify ();
                      loop ()
                  | Error _ -> loop ()))
      in
      loop ()

let read_loop connection kind subscription_id ~notify =
  let rec loop () =
    match Wei_eio_ws.Ws.recv connection with
    | Error _ | Ok (Wei_eio_ws.Ws.Close _) -> ()
    | Ok (Wei_eio_ws.Ws.Ping _ | Wei_eio_ws.Ws.Pong _) -> loop ()
    | Ok (Wei_eio_ws.Ws.Text text | Wei_eio_ws.Ws.Binary text) -> (
        match json text with
        | None -> loop ()
        | Some json -> (
            match Subscription.notification_of_json kind json with
            | Ok notification
              when String.equal notification.subscription subscription_id ->
                notify ();
                loop ()
            | _ -> loop ()))
  in
  loop ()

let cleanup connection subscription_id =
  try
    Eio.Cancel.protect (fun () ->
        (match
           Wei_eio_ws.Ws.send_text connection
             (unsubscribe_request subscription_id)
         with
        | _ -> ());
        (match
           Wei_eio_ws.Ws.close connection ~code:1000 ~reason:"watcher stopped"
             ()
         with
        | _ -> ());
        Wei_eio_ws.Ws.release connection)
  with _ -> Wei_eio_ws.Ws.release connection

let run ~sw ~clock websocket kind ~notify ~reconnects =
  let name =
    match kind with Subscription.New_heads -> "newHeads" | Logs _ -> "logs"
  in
  let connect () =
    match websocket.connect ~sw with
    | result -> result
    | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
    | exception _ ->
        Error
          (Wei_eio_ws.Ws.Connection
             "the WebSocket connection raised unexpectedly")
  in
  let rec loop ~had_connection ~attempt =
    match connect () with
    | Error _ ->
        Eio.Time.sleep clock (delay websocket.backoff ~name ~attempt);
        loop ~had_connection ~attempt:(attempt + 1)
    | Ok connection -> (
        match await_subscription connection kind ~notify with
        | Error _ ->
            Wei_eio_ws.Ws.release connection;
            Eio.Time.sleep clock (delay websocket.backoff ~name ~attempt);
            loop ~had_connection ~attempt:(attempt + 1)
        | Ok subscription_id ->
            if had_connection then Atomic.incr reconnects;
            notify ();
            Fun.protect
              ~finally:(fun () -> cleanup connection subscription_id)
              (fun () -> read_loop connection kind subscription_id ~notify);
            Wei_eio_ws.Ws.release connection;
            Eio.Time.sleep clock (delay websocket.backoff ~name ~attempt:1);
            loop ~had_connection:true ~attempt:1)
  in
  Eio.Fiber.fork ~sw (fun () -> loop ~had_connection:false ~attempt:1)
