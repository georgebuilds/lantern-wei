module Error = Wei.Error

type t = {
  name : string;
  send : string -> (string, Error.transport) result;
  children : t list option;
}

type https = Tls.Config.client

let default_https () = Wei_eio_ws.Ws_tls.default_client ()
let client_of_https = Wei_eio_ws.Ws_tls.client_of_flow

let retry_after headers =
  match Http.Header.get headers "retry-after" with
  | None -> None
  | Some value -> (
      match float_of_string_opt (String.trim value) with
      | Some seconds when Float.is_finite seconds && seconds >= 0. ->
          Some seconds
      | _ -> None)

let name_of_uri uri =
  match Uri.host uri with Some host -> host | None -> "http"

let uri_ip_literal = Wei_eio_ws.Ws_tls.uri_ip_literal

let http ~net ~clock ?https ?(headers = []) ?timeout_s
    ?(max_response_bytes = 16 * 1024 * 1024) ?name uri =
  if max_response_bytes <= 0 then
    invalid_arg "Transport.http: max_response_bytes must be positive";
  (match timeout_s with
  | Some seconds when (not (Float.is_finite seconds)) || seconds <= 0. ->
      invalid_arg "Transport.http: timeout_s must be positive"
  | _ -> ());
  let scheme =
    match Uri.scheme uri with
    | Some ("http" as scheme) | Some ("https" as scheme) -> scheme
    | Some scheme ->
        invalid_arg
          (Format.asprintf "Transport.http: unsupported URI scheme %S" scheme)
    | None -> invalid_arg "Transport.http: the URI must be absolute"
  in
  let ip_literal = uri_ip_literal uri in
  (match Uri.host uri with
  | None -> invalid_arg "Transport.http: the URI must have a host"
  | Some "" when ip_literal = None ->
      invalid_arg "Transport.http: the URI must have a host"
  | Some _ -> ());
  let name = Option.value name ~default:(name_of_uri uri) in
  (if String.equal scheme "https" then
     match Wei_eio_ws.Ws_tls.tls_host uri with
     | Ok _ -> ()
     | Error reason ->
         let endpoint =
           if String.equal name "" then Option.value ip_literal ~default:"https"
           else name
         in
         invalid_arg
           (Format.asprintf "Transport.http: HTTPS endpoint %s %s" endpoint
              reason));
  let https, https_error =
    if scheme = "https" then
      match https with
      | Some https -> (Some https, None)
      | None -> (
          match default_https () with
          | Ok https -> (Some https, None)
          | Error message -> (None, Some message))
    else (https, None)
  in
  let client =
    Cohttp_eio.Client.make ~https:(Option.map client_of_https https) net
  in
  let all_headers =
    Http.Header.of_list
      ([
         ("content-type", "application/json");
         ("accept", "application/json");
         ("user-agent", "wei_eio");
       ]
      @ headers)
  in
  let endpoint_error reason : (string, Error.transport) result =
    Error { endpoint = name; reason }
  in
  let run request_body =
    try
      Eio.Switch.run @@ fun sw ->
      let response, body =
        Cohttp_eio.Client.call client ~sw ~headers:all_headers
          ~body:(Cohttp_eio.Body.of_string request_body)
          `POST uri
      in
      let status = Http.Status.to_int (Http.Response.status response) in
      if status < 200 || status >= 300 then
        endpoint_error
          (Http_status
             {
               status;
               retry_after_s = retry_after (Http.Response.headers response);
             })
      else
        let reader =
          Eio.Buf_read.of_flow ~max_size:(max_response_bytes + 1) body
        in
        try
          let response_body = Eio.Buf_read.take_all reader in
          if String.length response_body > max_response_bytes then
            endpoint_error (Oversized_response { limit = max_response_bytes })
          else Ok response_body
        with Eio.Buf_read.Buffer_limit_exceeded ->
          endpoint_error (Oversized_response { limit = max_response_bytes })
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | (Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _) as exn ->
        endpoint_error (Tls (Printexc.to_string exn))
    | End_of_file -> endpoint_error (Connection "connection closed by peer")
    | exn -> endpoint_error (Connection (Printexc.to_string exn))
  in
  let send request_body =
    match https_error with
    | Some message -> endpoint_error (Tls message)
    | None -> (
        match timeout_s with
        | None -> run request_body
        | Some seconds -> (
            match
              Eio.Time.with_timeout clock seconds (fun () ->
                  Ok (run request_body))
            with
            | Ok result -> result
            | Error `Timeout -> endpoint_error Timeout))
  in
  { name; send; children = None }

let of_fun ~name send =
  {
    name;
    send =
      (fun body ->
        match send body with
        | Ok body -> Ok body
        | Error reason -> Error { endpoint = name; reason });
    children = None;
  }

let name transport = transport.name
let send transport body = transport.send body

type policy = {
  max_attempts : int;
  base_delay_s : float;
  max_delay_s : float;
  jitter_s : float;
}

let default_policy =
  { max_attempts = 3; base_delay_s = 0.1; max_delay_s = 2.0; jitter_s = 0.05 }

let default_max_retry_after_s = 60.0

let jitter_fraction ~name ~attempt =
  let value = Hashtbl.hash (name, attempt) land 0xffff in
  float_of_int value /. 65535.0

let backoff ~policy ~max_retry_after_s ~name ~attempt error =
  let exponential =
    if attempt > 62 then policy.max_delay_s
    else
      let raw = policy.base_delay_s *. (2. ** float_of_int (attempt - 1)) in
      Float.min raw policy.max_delay_s
  in
  let jitter = jitter_fraction ~name ~attempt *. policy.jitter_s in
  let delay = exponential +. jitter in
  match error.Error.reason with
  | Error.Http_status { retry_after_s = Some seconds; _ }
    when Float.is_finite seconds && seconds >= 0. ->
      Float.max delay (Float.min seconds max_retry_after_s)
  | _ -> delay

let valid_non_negative_delay value = Float.is_finite value && value >= 0.

let retry ~clock ?(policy = default_policy) ?max_retry_after_s transport =
  if policy.max_attempts < 1 then
    invalid_arg "Transport.retry: max_attempts must be positive";
  if
    not
      (valid_non_negative_delay policy.base_delay_s
      && valid_non_negative_delay policy.max_delay_s
      && valid_non_negative_delay policy.jitter_s)
  then invalid_arg "Transport.retry: delays must be finite and non-negative";
  let max_retry_after_s =
    match max_retry_after_s with
    | None -> Float.max default_max_retry_after_s policy.max_delay_s
    | Some cap ->
        if not (valid_non_negative_delay cap) then
          invalid_arg
            "Transport.retry: max_retry_after_s must be finite and non-negative"
        else cap
  in
  let send body =
    let rec attempt number =
      match transport.send body with
      | Ok _ as result -> result
      | Error error as result ->
          if
            number >= policy.max_attempts
            || not (Error.is_retryable (Error.Transport error))
          then result
          else (
            Eio.Time.sleep clock
              (backoff ~policy ~max_retry_after_s ~name:transport.name
                 ~attempt:number error);
            attempt (number + 1))
    in
    attempt 1
  in
  { name = transport.name; send; children = Some [ transport ] }

let demote order transport =
  let rec update () =
    let current = Atomic.get order in
    let next =
      List.filter (fun candidate -> candidate != transport) current
      @ [ transport ]
    in
    if not (Atomic.compare_and_set order current next) then update ()
  in
  update ()

let fallback ?(rank = true) transports =
  let order = Atomic.make transports in
  let name = "fallback" in
  let send body =
    let current = Atomic.get order in
    let rec loop = function
      | [] ->
          Error ({ endpoint = name; reason = No_endpoints } : Error.transport)
      | transport :: rest -> (
          match transport.send body with
          | Ok _ as result -> result
          | Error error -> (
              if rank then demote order transport;
              match rest with [] -> Error error | _ -> loop rest))
    in
    loop current
  in
  { name; send; children = Some transports }

let rec endpoints transport =
  match transport.children with
  | None -> [ transport ]
  | Some children -> List.concat_map endpoints children
