module Error = Wei.Error

type t = {
  name : string;
  send : string -> (string, Error.transport) result;
  children : t list option;
}

type https = Tls.Config.client

let ensure_rng () =
  match Mirage_crypto_rng.default_generator () with
  | _ -> ()
  | exception Mirage_crypto_rng.No_default_generator ->
      Mirage_crypto_rng_unix.use_default ()

let default_https () =
  match Ca_certs.authenticator () with
  | Error (`Msg message) -> Error message
  | Ok authenticator -> (
      match Tls.Config.client ~authenticator () with
      | Error (`Msg message) -> Error message
      | Ok config ->
          ensure_rng ();
          Ok config)

let client_of_https config uri flow =
  let host =
    match Uri.host uri with
    | None -> None
    | Some host -> (
        match Domain_name.of_string host with
        | Error _ -> None
        | Ok name -> (
            match Domain_name.host name with
            | Ok host -> Some host
            | Error _ -> None))
  in
  Tls_eio.client_of_flow config ?host flow

let retry_after headers =
  match Http.Header.get headers "retry-after" with
  | None -> None
  | Some value -> (
      match float_of_string_opt (String.trim value) with
      | Some seconds when seconds >= 0. -> Some seconds
      | _ -> None)

let name_of_uri uri =
  match Uri.host uri with Some host -> host | None -> "http"

let is_ipv4_literal host =
  let is_digit = function '0' .. '9' -> true | _ -> false in
  match String.split_on_char '.' host with
  | [ a; b; c; d ] ->
      List.for_all
        (fun part -> String.length part > 0 && String.for_all is_digit part)
        [ a; b; c; d ]
  | _ -> false

let is_ip_literal host = is_ipv4_literal host || String.contains host ':'

(* uri 4.0.0 reports an empty host and keeps a bracketed IPv6 authority at the
   start of the path. Recover that literal so the rejection message names it. *)
let percent_bracketed_host path =
  let find pattern start =
    let rec loop index =
      if index + 3 > String.length path then None
      else if String.equal (String.sub path index 3) pattern then Some index
      else loop (index + 1)
    in
    loop start
  in
  match find "%5B" 0 with
  | None -> None
  | Some start -> (
      match find "%5D" (start + 3) with
      | None -> None
      | Some stop -> Some (String.sub path (start + 3) (stop - start - 3)))

let uri_ip_literal uri =
  match Uri.host uri with
  | Some host when String.length host > 0 && is_ip_literal host -> Some host
  | Some "" -> percent_bracketed_host (Uri.path uri)
  | _ -> None

let http ~net ~clock ?https ?(headers = []) ?timeout_s
    ?(max_response_bytes = 16 * 1024 * 1024) ?name uri =
  if max_response_bytes <= 0 then
    invalid_arg "Transport.http: max_response_bytes must be positive";
  (match timeout_s with
  | Some seconds when seconds <= 0. ->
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
  (match (scheme, ip_literal) with
  | "https", Some host ->
      let endpoint = if String.equal name "" then host else name in
      invalid_arg
        (Format.asprintf
           "Transport.http: HTTPS endpoint %s has IP literal host %s; use a \
            DNS hostname so the TLS certificate can be verified"
           endpoint host)
  | _ -> ());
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

let jitter_fraction ~name ~attempt =
  let value = Hashtbl.hash (name, attempt) land 0xffff in
  float_of_int value /. 65535.0

let backoff ~policy ~name ~attempt error =
  let exponential = policy.base_delay_s *. (2. ** float_of_int (attempt - 1)) in
  let exponential = Float.min exponential policy.max_delay_s in
  let jitter = jitter_fraction ~name ~attempt *. policy.jitter_s in
  let delay = exponential +. jitter in
  match error.Error.reason with
  | Error.Http_status { retry_after_s = Some seconds; _ } ->
      Float.max delay seconds
  | _ -> delay

let retry ~clock ?(policy = default_policy) transport =
  if policy.max_attempts < 1 then
    invalid_arg "Transport.retry: max_attempts must be positive";
  if policy.base_delay_s < 0. || policy.max_delay_s < 0. || policy.jitter_s < 0.
  then invalid_arg "Transport.retry: delays must not be negative";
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
              (backoff ~policy ~name:transport.name ~attempt:number error);
            attempt (number + 1))
    in
    attempt 1
  in
  { name = transport.name; send; children = Some [ transport ] }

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
              if rank then
                Atomic.set order
                  (List.filter (fun candidate -> candidate != transport) current
                  @ [ transport ]);
              match rest with [] -> Error error | _ -> loop rest))
    in
    loop current
  in
  { name; send; children = Some transports }

let rec endpoints transport =
  match transport.children with
  | None -> [ transport ]
  | Some children -> List.concat_map endpoints children
