open Wei

type backoff = {
  initial_delay_s : float;
  max_delay_s : float;
  jitter_s : float;
}

let default_backoff =
  { initial_delay_s = 0.5; max_delay_s = 30.0; jitter_s = 0.25 }

let check_backoff backoff =
  if
    (not (Float.is_finite backoff.initial_delay_s))
    || backoff.initial_delay_s <= 0.
  then invalid_arg "Watch.websocket: initial_delay_s must be positive";
  if
    (not (Float.is_finite backoff.max_delay_s))
    || backoff.max_delay_s < backoff.initial_delay_s
  then
    invalid_arg "Watch.websocket: max_delay_s must not be below initial_delay_s";
  if (not (Float.is_finite backoff.jitter_s)) || backoff.jitter_s < 0. then
    invalid_arg "Watch.websocket: jitter_s must not be negative"

type websocket = {
  connect : sw:Eio.Switch.t -> (Wei_eio_ws.Ws.t, Wei_eio_ws.Ws.error) result;
  timeout_s : float option;
  backoff : backoff;
}

let websocket ~net ~clock ?https ?headers ?timeout_s ?max_message_bytes
    ?(backoff = default_backoff) uri =
  check_backoff backoff;
  (match timeout_s with
  | Some seconds when (not (Float.is_finite seconds)) || seconds <= 0. ->
      invalid_arg "Watch.websocket: timeout_s must be positive"
  | _ -> ());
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
    timeout_s;
    backoff;
  }

let jitter_fraction ~name ~attempt =
  float_of_int (Hashtbl.hash (name, attempt) land 0xFFFF) /. 65535.0

let delay backoff ~name ~attempt =
  let exponential =
    if attempt > 62 then backoff.max_delay_s
    else
      Float.min
        (backoff.initial_delay_s *. (2. ** float_of_int (attempt - 1)))
        backoff.max_delay_s
  in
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

let await_subscription ~clock ~timeout_s connection kind ~notify =
  let run () =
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
                    match
                      Rpc.decode_response ~id:1 (Rpc.Subscribe kind) json
                    with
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
  in
  match timeout_s with
  | None -> run ()
  | Some seconds -> (
      match Eio.Time.with_timeout clock seconds (fun () -> Ok (run ())) with
      | Ok result -> result
      | Error `Timeout -> Error Wei_eio_ws.Ws.Timeout)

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

let cleanup_timeout_s = 1.0

let cleanup ~clock ~graceful connection subscription_id =
  Fun.protect
    ~finally:(fun () -> Wei_eio_ws.Ws.release connection)
    (fun () ->
      if graceful then
        try
          Eio.Cancel.protect (fun () ->
              ignore
                (Eio.Time.with_timeout clock cleanup_timeout_s (fun () ->
                     (match
                        Wei_eio_ws.Ws.send_text connection
                          (unsubscribe_request subscription_id)
                      with
                     | _ -> ());
                     (match
                        Wei_eio_ws.Ws.close connection ~code:1000
                          ~reason:"watcher stopped" ()
                      with
                     | _ -> ());
                     Ok ())))
        with _ -> ())

let run ~sw ~clock websocket kind ~notify ~reconnects =
  let name =
    match kind with Subscription.New_heads -> "newHeads" | Logs _ -> "logs"
  in
  let connect ~sw:conn_sw =
    match websocket.connect ~sw:conn_sw with
    | result -> result
    | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
    | exception _ ->
        Error
          (Wei_eio_ws.Ws.Connection
             "the WebSocket connection raised unexpectedly")
  in
  let next_attempt attempt = if attempt < 63 then attempt + 1 else 63 in
  let run_session ~had_connection ~attempt =
    Eio.Switch.run @@ fun conn_sw ->
    match connect ~sw:conn_sw with
    | Error _ -> (`Failed, had_connection, attempt)
    | Ok connection -> (
        match
          await_subscription ~clock ~timeout_s:websocket.timeout_s connection
            kind ~notify
        with
        | Error _ ->
            Wei_eio_ws.Ws.release connection;
            (`Failed, had_connection, attempt)
        | Ok subscription_id ->
            let connected_at = Eio.Time.now clock in
            if had_connection then Atomic.incr reconnects;
            notify ();
            let exited_normally = ref false in
            Fun.protect
              ~finally:(fun () ->
                cleanup ~clock ~graceful:(not !exited_normally) connection
                  subscription_id)
              (fun () ->
                read_loop connection kind subscription_id ~notify;
                exited_normally := true);
            let elapsed = Eio.Time.now clock -. connected_at in
            let attempt =
              if elapsed >= websocket.backoff.max_delay_s then 1 else attempt
            in
            (`Disconnected, true, attempt))
  in
  let rec loop ~had_connection ~attempt =
    let _outcome, had_connection, attempt =
      run_session ~had_connection ~attempt
    in
    Eio.Time.sleep clock (delay websocket.backoff ~name ~attempt);
    loop ~had_connection ~attempt:(next_attempt attempt)
  in
  Eio.Fiber.fork ~sw (fun () -> loop ~had_connection:false ~attempt:1)
