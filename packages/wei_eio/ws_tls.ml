let ensure_rng () =
  match Mirage_crypto_rng.default_generator () with
  | _ -> ()
  | exception Mirage_crypto_rng.No_default_generator ->
      Mirage_crypto_rng_unix.use_default ()

let default_client () =
  match Ca_certs.authenticator () with
  | Error (`Msg message) -> Error message
  | Ok authenticator -> (
      match Tls.Config.client ~authenticator () with
      | Error (`Msg message) -> Error message
      | Ok config ->
          ensure_rng ();
          Ok config)

let client_of_flow config uri flow =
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
