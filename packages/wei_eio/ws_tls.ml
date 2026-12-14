let rng_mutex = Mutex.create ()

let ensure_rng () =
  match Mirage_crypto_rng.default_generator () with
  | _ -> ()
  | exception Mirage_crypto_rng.No_default_generator ->
      Mutex.lock rng_mutex;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock rng_mutex)
        (fun () ->
          match Mirage_crypto_rng.default_generator () with
          | _ -> ()
          | exception Mirage_crypto_rng.No_default_generator ->
              Mirage_crypto_rng_unix.use_default ())

let default_client () =
  match Ca_certs.authenticator () with
  | Error (`Msg message) -> Error message
  | Ok authenticator -> (
      match Tls.Config.client ~authenticator () with
      | Error (`Msg message) -> Error message
      | Ok config ->
          ensure_rng ();
          Ok config)

let is_digit = function '0' .. '9' -> true | _ -> false

let is_hex_digit = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let strip_trailing_dot host =
  let len = String.length host in
  if len > 0 && host.[len - 1] = '.' then String.sub host 0 (len - 1) else host

let is_numeric_ipv4_label part =
  let len = String.length part in
  len > 0
  && (String.for_all is_digit part
     || len > 2
        && part.[0] = '0'
        && (part.[1] = 'x' || part.[1] = 'X')
        && String.for_all is_hex_digit (String.sub part 2 (len - 2)))

let is_ipv4_literal host =
  let host = strip_trailing_dot host in
  match String.split_on_char '.' host with
  | [ _ ] as parts -> List.for_all is_numeric_ipv4_label parts
  | ([ _; _ ] | [ _; _; _ ] | [ _; _; _; _ ]) as parts ->
      List.for_all is_numeric_ipv4_label parts
  | _ -> false

let is_ip_literal host = is_ipv4_literal host || String.contains host ':'

(* uri 4.0.0 reports an empty host and keeps a bracketed IPv6 authority at the
   start of the path. Recover that literal so the rejection message names it. *)
let percent_bracketed_host path =
  let find pattern start =
    let rec loop index =
      if index + 3 > String.length path then None
      else if
        String.equal (String.uppercase_ascii (String.sub path index 3)) pattern
      then Some index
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

let tls_host uri =
  match uri_ip_literal uri with
  | Some host ->
      Error
        (Format.asprintf
           "has IP literal host %s; use a DNS hostname so the TLS certificate \
            can be verified"
           host)
  | None -> (
      match Uri.host uri with
      | None | Some "" -> Error "has no host"
      | Some host -> (
          match Domain_name.of_string host with
          | Error _ ->
              Error
                (Format.asprintf
                   "has invalid DNS hostname %S; use a valid DNS hostname so \
                    the TLS certificate can be verified"
                   host)
          | Ok name -> (
              match Domain_name.host name with
              | Ok hostname -> Ok hostname
              | Error _ ->
                  Error
                    (Format.asprintf
                       "has invalid DNS hostname %S; use a valid DNS hostname \
                        so the TLS certificate can be verified"
                       host))))

let client_of_flow config uri flow =
  match tls_host uri with
  | Ok host -> Tls_eio.client_of_flow config ~host flow
  | Error reason -> invalid_arg ("Ws_tls.client_of_flow: " ^ reason)
