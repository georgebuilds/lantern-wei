(* Sign-In with Ethereum, EIP-4361. *)

type t = {
  scheme : string option;
  domain : string;
  address : Address.t;
  statement : string option;
  uri : string;
  chain_id : U256.t;
  nonce : string;
  issued_at : string;
  expiration_time : string option;
  not_before : string option;
  request_id : string option;
  resources : string list;
}

type error =
  | Too_large
  | Too_many_resources
  | Invalid_scheme
  | Invalid_domain
  | Invalid_address
  | Invalid_statement
  | Invalid_uri
  | Invalid_version
  | Invalid_chain_id
  | Invalid_nonce
  | Invalid_timestamp of string
  | Invalid_request_id
  | Missing_field of string
  | Invalid_first_line
  | Unexpected_line of int
  | Duplicate_field of string
  | Out_of_order of string
  | Signature of Signature.error
  | Wrong_signer of Address.t

type limits = { max_bytes : int; max_resources : int; max_nonce_length : int }

let default_limits =
  { max_bytes = 64 * 1024; max_resources = 32; max_nonce_length = 128 }

let pp_error ppf = function
  | Too_large -> Format.pp_print_string ppf "SIWE message is too large"
  | Too_many_resources -> Format.pp_print_string ppf "too many SIWE resources"
  | Invalid_scheme -> Format.pp_print_string ppf "invalid SIWE scheme"
  | Invalid_domain -> Format.pp_print_string ppf "invalid SIWE domain"
  | Invalid_address -> Format.pp_print_string ppf "invalid SIWE address"
  | Invalid_statement -> Format.pp_print_string ppf "invalid SIWE statement"
  | Invalid_uri -> Format.pp_print_string ppf "invalid SIWE URI"
  | Invalid_version -> Format.pp_print_string ppf "SIWE version must be 1"
  | Invalid_chain_id -> Format.pp_print_string ppf "invalid SIWE chain id"
  | Invalid_nonce -> Format.pp_print_string ppf "invalid SIWE nonce"
  | Invalid_timestamp field ->
      Format.fprintf ppf "invalid SIWE timestamp in %s" field
  | Invalid_request_id -> Format.pp_print_string ppf "invalid SIWE request id"
  | Missing_field field -> Format.fprintf ppf "SIWE message is missing %s" field
  | Invalid_first_line -> Format.pp_print_string ppf "invalid SIWE first line"
  | Unexpected_line line ->
      Format.fprintf ppf "unexpected content on SIWE line %d" line
  | Duplicate_field field -> Format.fprintf ppf "duplicate SIWE field %s" field
  | Out_of_order field ->
      Format.fprintf ppf "SIWE field %s is out of order" field
  | Signature error -> Signature.pp_error ppf error
  | Wrong_signer address ->
      Format.fprintf ppf "signature is by %a, not by the message address"
        Address.pp address

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let ends_with suffix text =
  String.length text >= String.length suffix
  && String.sub text
       (String.length text - String.length suffix)
       (String.length suffix)
     = suffix

let is_ascii_printable character =
  let code = Char.code character in
  code >= 0x20 && code <= 0x7e

let valid_scheme scheme =
  let is_alpha = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false in
  let is_rest = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '+' | '-' | '.' -> true
    | _ -> false
  in
  String.length scheme > 0
  && is_alpha scheme.[0]
  && String.for_all is_rest scheme

let valid_ipv4_address text =
  let valid_octet part =
    let len = String.length part in
    len >= 1 && len <= 3
    && (len = 1 || part.[0] <> '0')
    && String.for_all (function '0' .. '9' -> true | _ -> false) part
    &&
    match int_of_string_opt part with
    | Some n -> n >= 0 && n <= 255
    | None -> false
  in
  match String.split_on_char '.' text with
  | [ a; b; c; d ] ->
      valid_octet a && valid_octet b && valid_octet c && valid_octet d
  | _ -> false

let valid_ipv6_address host =
  let is_hex = function
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
    | _ -> false
  in
  let valid_h16 part =
    let len = String.length part in
    len >= 1 && len <= 4 && String.for_all is_hex part
  in
  let count_groups parts =
    let rec loop count = function
      | [] -> Some count
      | [ last ] when String.contains last '.' ->
          if valid_ipv4_address last then Some (count + 2) else None
      | part :: rest -> if valid_h16 part then loop (count + 1) rest else None
    in
    loop 0 parts
  in
  let length = String.length host in
  if length < 2 then false
  else
    let rec find_double index found =
      if index + 1 >= length then Ok found
      else if host.[index] = ':' && host.[index + 1] = ':' then
        match found with
        | Some _ -> Error ()
        | None -> find_double (index + 2) (Some index)
      else find_double (index + 1) found
    in
    match find_double 0 None with
    | Error () -> false
    | Ok None -> (
        if host.[0] = ':' || host.[length - 1] = ':' then false
        else
          match count_groups (String.split_on_char ':' host) with
          | Some 8 -> true
          | _ -> false)
    | Ok (Some double_idx) -> (
        let left = String.sub host 0 double_idx in
        let right =
          String.sub host (double_idx + 2) (length - double_idx - 2)
        in
        if
          (left <> "" && (left.[0] = ':' || left.[String.length left - 1] = ':'))
          || right <> ""
             && (right.[0] = ':' || right.[String.length right - 1] = ':')
          || String.contains left '.'
        then false
        else
          let left_count =
            if left = "" then Some 0
            else count_groups (String.split_on_char ':' left)
          in
          let right_count =
            if right = "" then Some 0
            else count_groups (String.split_on_char ':' right)
          in
          match (left_count, right_count) with
          | Some l, Some r -> l + r <= 7
          | _ -> false)

let valid_ipvfuture host =
  let is_hex = function
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
    | _ -> false
  in
  let is_tail = function
    | 'a' .. 'z'
    | 'A' .. 'Z'
    | '0' .. '9'
    | '-' | '.' | '_' | '~' | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+'
    | ',' | ';' | '=' | ':' ->
        true
    | _ -> false
  in
  String.length host >= 4
  && (host.[0] = 'v' || host.[0] = 'V')
  &&
  match String.index_from_opt host 1 '.' with
  | None -> false
  | Some dot ->
      let ver = String.sub host 1 (dot - 1) in
      let tail = String.sub host (dot + 1) (String.length host - dot - 1) in
      String.length ver > 0
      && String.for_all is_hex ver
      && String.length tail > 0
      && String.for_all is_tail tail

let valid_ip_literal host = valid_ipv6_address host || valid_ipvfuture host

let valid_domain domain =
  let valid_host host =
    String.length host > 0
    && (not (String.contains host '@'))
    && (not (String.contains host '?'))
    && (not (String.contains host '#'))
    && (not (String.contains host '/'))
    && host.[0] <> '.'
    && host.[String.length host - 1] <> '.'
    && (not
          (let rec check index =
             index + 1 < String.length host
             && ((host.[index] = '.' && host.[index + 1] = '.')
                || check (index + 1))
           in
           check 0))
    && String.for_all
         (function
           | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' -> true
           | _ -> false)
         host
  in
  let valid_port port =
    String.length port > 0
    && String.for_all (function '0' .. '9' -> true | _ -> false) port
    &&
    match int_of_string_opt port with
    | Some value -> value > 0 && value <= 65535
    | None -> false
  in
  if String.length domain = 0 then false
  else if domain.[0] = '[' then
    match String.index_opt domain ']' with
    | None -> false
    | Some close ->
        let host = String.sub domain 1 (close - 1) in
        let rest =
          String.sub domain (close + 1) (String.length domain - close - 1)
        in
        valid_ip_literal host
        && (rest = ""
           || String.length rest > 1
              && rest.[0] = ':'
              && valid_port (String.sub rest 1 (String.length rest - 1)))
  else
    match String.rindex_opt domain ':' with
    | None -> valid_host domain
    | Some index ->
        let host = String.sub domain 0 index in
        let port =
          String.sub domain (index + 1) (String.length domain - index - 1)
        in
        valid_host host && valid_port port

let valid_uri text =
  match String.index_opt text ':' with
  | None -> false
  | Some index ->
      let scheme = String.sub text 0 index in
      let rest = String.sub text (index + 1) (String.length text - index - 1) in
      valid_scheme scheme
      && String.length rest > 0
      && String.for_all
           (fun character ->
             let code = Char.code character in
             code > 0x20 && code <> 0x7f)
           rest

let valid_statement statement = String.for_all is_ascii_printable statement

let valid_nonce ?(max_length = 128) nonce =
  let is_alnum = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | _ -> false
  in
  String.length nonce >= 8
  && String.length nonce <= max_length
  && String.for_all is_alnum nonce

let valid_request_id request_id =
  String.for_all
    (fun character ->
      let code = Char.code character in
      code > 0x20 && code < 0x7f)
    request_id

let days_in_month year month =
  match month with
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 ->
      if (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0 then 29
      else 28
  | _ -> 0

let digits text start count =
  let rec loop index remaining =
    if remaining = 0 then true
    else
      match text.[index] with
      | '0' .. '9' -> loop (index + 1) (remaining - 1)
      | _ -> false
  in
  start + count <= String.length text && loop start count

let number text start count =
  if not (digits text start count) then None
  else Some (int_of_string (String.sub text start count))

let valid_timestamp text =
  let length = String.length text in
  if
    length < 20
    || text.[4] <> '-'
    || text.[7] <> '-'
    || text.[10] <> 'T'
    || text.[13] <> ':'
    || text.[16] <> ':'
    || text.[length - 1] <> 'Z'
  then false
  else
    let fraction_ok =
      if length = 20 then true
      else
        text.[19] = '.'
        && length > 21
        && String.for_all
             (function '0' .. '9' -> true | _ -> false)
             (String.sub text 20 (length - 21))
    in
    if not fraction_ok then false
    else
      match
        ( number text 0 4,
          number text 5 2,
          number text 8 2,
          number text 11 2,
          number text 14 2,
          number text 17 2 )
      with
      | Some year, Some month, Some day, Some hour, Some minute, Some second ->
          month >= 1 && month <= 12 && day >= 1
          && day <= days_in_month year month
          && hour >= 0 && hour <= 23 && minute >= 0 && minute <= 59
          && second >= 0 && second <= 60
      | _ -> false

let make ?scheme ~domain ~address ?statement ~uri ~chain_id ~nonce ~issued_at
    ?expiration_time ?not_before ?request_id ?(resources = []) () =
  if U256.equal chain_id U256.zero then Error Invalid_chain_id
  else if not (valid_domain domain) then Error Invalid_domain
  else
    match scheme with
    | Some scheme when not (valid_scheme scheme) -> Error Invalid_scheme
    | _ ->
        let statement =
          match statement with Some "" -> None | value -> value
        in
        if
          match statement with
          | Some statement -> not (valid_statement statement)
          | None -> false
        then Error Invalid_statement
        else if not (valid_uri uri) then Error Invalid_uri
        else if not (valid_nonce nonce) then Error Invalid_nonce
        else if not (valid_timestamp issued_at) then
          Error (Invalid_timestamp "Issued At")
        else if
          match expiration_time with
          | Some value -> not (valid_timestamp value)
          | None -> false
        then Error (Invalid_timestamp "Expiration Time")
        else if
          match not_before with
          | Some value -> not (valid_timestamp value)
          | None -> false
        then Error (Invalid_timestamp "Not Before")
        else if
          match request_id with
          | Some value -> not (valid_request_id value)
          | None -> false
        then Error Invalid_request_id
        else if List.length resources > default_limits.max_resources then
          Error Too_many_resources
        else if not (List.for_all valid_uri resources) then Error Invalid_uri
        else
          Ok
            {
              scheme;
              domain;
              address;
              statement;
              uri;
              chain_id;
              nonce;
              issued_at;
              expiration_time;
              not_before;
              request_id;
              resources;
            }

let scheme message = message.scheme
let domain message = message.domain
let address message = message.address
let statement message = message.statement
let uri message = message.uri
let chain_id message = message.chain_id
let nonce message = message.nonce
let issued_at message = message.issued_at
let expiration_time message = message.expiration_time
let not_before message = message.not_before
let request_id message = message.request_id
let resources message = message.resources
let version _ = "1"

let to_string message =
  let buffer = Buffer.create 256 in
  Buffer.add_string buffer
    (match message.scheme with Some scheme -> scheme ^ "://" | None -> "");
  Buffer.add_string buffer message.domain;
  Buffer.add_string buffer " wants you to sign in with your Ethereum account:\n";
  Buffer.add_string buffer (Address.to_checksum message.address);
  Buffer.add_string buffer "\n\n";
  (match message.statement with
  | Some statement ->
      Buffer.add_string buffer statement;
      Buffer.add_string buffer "\n\n"
  | None -> Buffer.add_string buffer "\n");
  Buffer.add_string buffer ("URI: " ^ message.uri ^ "\n");
  Buffer.add_string buffer "Version: 1\n";
  Buffer.add_string buffer
    ("Chain ID: " ^ U256.to_string message.chain_id ^ "\n");
  Buffer.add_string buffer ("Nonce: " ^ message.nonce ^ "\n");
  Buffer.add_string buffer ("Issued At: " ^ message.issued_at);
  Option.iter
    (fun value -> Buffer.add_string buffer ("\nExpiration Time: " ^ value))
    message.expiration_time;
  Option.iter
    (fun value -> Buffer.add_string buffer ("\nNot Before: " ^ value))
    message.not_before;
  Option.iter
    (fun value -> Buffer.add_string buffer ("\nRequest ID: " ^ value))
    message.request_id;
  if message.resources <> [] then (
    Buffer.add_string buffer "\nResources:";
    List.iter
      (fun resource -> Buffer.add_string buffer ("\n- " ^ resource))
      message.resources);
  Buffer.contents buffer

let equal (left : t) (right : t) =
  Option.equal String.equal left.scheme right.scheme
  && String.equal left.domain right.domain
  && Address.equal left.address right.address
  && Option.equal String.equal left.statement right.statement
  && String.equal left.uri right.uri
  && U256.equal left.chain_id right.chain_id
  && String.equal left.nonce right.nonce
  && String.equal left.issued_at right.issued_at
  && Option.equal String.equal left.expiration_time right.expiration_time
  && Option.equal String.equal left.not_before right.not_before
  && Option.equal String.equal left.request_id right.request_id
  && List.equal String.equal left.resources right.resources

let pp ppf message = Format.pp_print_string ppf (to_string message)
let hash message = Message.hash (to_string message)
let sign secret_key message = Message.sign secret_key (to_string message)

let verify message signature =
  match Message.recover (to_string message) signature with
  | Error error -> Error (Signature error)
  | Ok signer ->
      if Address.equal signer message.address then Ok ()
      else Error (Wrong_signer signer)

(* Parsing. *)

let parse_first_line line =
  let suffix = " wants you to sign in with your Ethereum account:" in
  if not (ends_with suffix line) then Error Invalid_first_line
  else
    let prefix =
      String.sub line 0 (String.length line - String.length suffix)
    in
    match
      let rec find index =
        if index + 3 > String.length prefix then None
        else if
          prefix.[index] = ':'
          && prefix.[index + 1] = '/'
          && prefix.[index + 2] = '/'
        then Some index
        else find (index + 1)
      in
      find 0
    with
    | Some index ->
        let scheme = String.sub prefix 0 index in
        let domain =
          String.sub prefix (index + 3) (String.length prefix - index - 3)
        in
        if not (valid_scheme scheme) then Error Invalid_scheme
        else if not (valid_domain domain) then Error Invalid_domain
        else Ok (Some scheme, domain)
    | None ->
        if not (valid_domain prefix) then Error Invalid_domain
        else Ok (None, prefix)

let parse_field line prefix =
  if starts_with prefix line then
    Some
      (String.sub line (String.length prefix)
         (String.length line - String.length prefix))
  else None

let parse_chain_id text =
  if
    String.length text = 0
    || (String.length text > 1 && text.[0] = '0')
    || not (String.for_all (function '0' .. '9' -> true | _ -> false) text)
  then Error Invalid_chain_id
  else
    match U256.of_string text with
    | Ok value when not (U256.equal value U256.zero) -> Ok value
    | _ -> Error Invalid_chain_id

let rec parse ?(limits = default_limits) text =
  if
    limits.max_bytes < 0 || limits.max_resources < 0
    || limits.max_nonce_length < 0
  then invalid_arg "Siwe.parse: negative limit";
  if String.length text > limits.max_bytes then Error Too_large
  else if String.contains text '\r' then Error Invalid_first_line
  else
    let lines = String.split_on_char '\n' text in
    match lines with
    | first :: address_line :: "" :: rest -> (
        match parse_first_line first with
        | Error _ as error -> error
        | Ok (scheme, domain) -> (
            match Address.of_string address_line with
            | Error _ -> Error Invalid_address
            | Ok address -> (
                if not (String.equal address_line (Address.to_checksum address))
                then Error Invalid_address
                else
                  match rest with
                  | "" :: rest ->
                      parse_fields ~start_line:5 limits scheme domain address
                        None rest
                  | statement :: "" :: rest ->
                      if valid_statement statement then
                        parse_fields ~start_line:6 limits scheme domain address
                          (Some statement) rest
                      else Error Invalid_statement
                  | _ -> Error Invalid_first_line)))
    | _ -> Error Invalid_first_line

(* A phase machine: [state] tracks the required fields, and [last_optional] plus
   [seen_optional] enforce optional order and uniqueness. A recursive-descent
   parser that carries the phase and accumulated fields as parameters would be
   easier to audit; it is a cleanup candidate, not part of this change. See
   docs/knowledge/siwe.md. *)
and parse_fields ~start_line limits scheme domain address statement lines =
  let error = ref None in
  let fail value = if !error = None then error := Some value in
  let state = ref 0 in
  let last_optional = ref (-1) in
  let seen_optional = ref 0 in
  let resources_started = ref false in
  let uri = ref None in
  let chain_id = ref None in
  let nonce = ref None in
  let issued_at = ref None in
  let expiration_time = ref None in
  let not_before = ref None in
  let request_id = ref None in
  let resources = ref [] in
  List.iteri
    (fun index line ->
      if !error = None then
        let line_number = start_line + index in
        if !state = 0 then
          match parse_field line "URI: " with
          | Some value ->
              if not (valid_uri value) then fail Invalid_uri;
              uri := Some value;
              state := 1
          | None -> fail (Missing_field "URI")
        else if !state = 1 then
          match parse_field line "Version: " with
          | Some value ->
              if value <> "1" then fail Invalid_version;
              state := 2
          | None -> fail (Missing_field "Version")
        else if !state = 2 then
          match parse_field line "Chain ID: " with
          | Some value -> (
              match parse_chain_id value with
              | Error error -> fail error
              | Ok value ->
                  chain_id := Some value;
                  state := 3)
          | None -> fail (Missing_field "Chain ID")
        else if !state = 3 then
          match parse_field line "Nonce: " with
          | Some value ->
              if not (valid_nonce ~max_length:limits.max_nonce_length value)
              then fail Invalid_nonce;
              nonce := Some value;
              state := 4
          | None -> fail (Missing_field "Nonce")
        else if !state = 4 then
          match parse_field line "Issued At: " with
          | Some value ->
              if not (valid_timestamp value) then
                fail (Invalid_timestamp "Issued At");
              issued_at := Some value;
              state := 5
          | None -> fail (Missing_field "Issued At")
        else if !resources_started then
          if String.equal line "Resources:" then
            fail (Duplicate_field "Resources")
          else if starts_with "- " line then
            if List.length !resources >= limits.max_resources then
              fail Too_many_resources
            else
              let resource = String.sub line 2 (String.length line - 2) in
              if not (valid_uri resource) then fail Invalid_uri
              else resources := List.cons resource !resources
          else fail (Unexpected_line line_number)
        else
          let optional position prefix target field =
            match parse_field line prefix with
            | None -> false
            | Some value ->
                if !seen_optional land (1 lsl position) <> 0 then
                  fail (Duplicate_field field)
                else if position < !last_optional then fail (Out_of_order field)
                else (
                  seen_optional := !seen_optional lor (1 lsl position);
                  last_optional := position;
                  target := Some value);
                true
          in
          if optional 0 "Expiration Time: " expiration_time "Expiration Time"
          then ()
          else if optional 1 "Not Before: " not_before "Not Before" then ()
          else if optional 2 "Request ID: " request_id "Request ID" then ()
          else if String.equal line "Resources:" then (
            seen_optional := !seen_optional lor (1 lsl 3);
            last_optional := 3;
            resources_started := true)
          else fail (Unexpected_line line_number))
    lines;
  if !error = None && !state < 5 then
    fail
      (Missing_field
         (match !state with
         | 0 -> "URI"
         | 1 -> "Version"
         | 2 -> "Chain ID"
         | 3 -> "Nonce"
         | _ -> "Issued At"));
  match !error with
  | Some error -> Error error
  | None -> (
      match (!uri, !chain_id, !nonce, !issued_at) with
      | Some uri, Some chain_id, Some nonce, Some issued_at -> (
          Option.iter
            (fun value ->
              if not (valid_timestamp value) then
                fail (Invalid_timestamp "Expiration Time"))
            !expiration_time;
          Option.iter
            (fun value ->
              if not (valid_timestamp value) then
                fail (Invalid_timestamp "Not Before"))
            !not_before;
          Option.iter
            (fun value ->
              if not (valid_request_id value) then fail Invalid_request_id)
            !request_id;
          if !resources_started && !resources = [] then
            fail (Missing_field "Resources");
          match !error with
          | Some error -> Error error
          | None ->
              let resources = List.rev !resources in
              if List.length resources > limits.max_resources then
                Error Too_many_resources
              else
                Ok
                  {
                    scheme;
                    domain;
                    address;
                    statement;
                    uri;
                    chain_id;
                    nonce;
                    issued_at;
                    expiration_time = !expiration_time;
                    not_before = !not_before;
                    request_id = !request_id;
                    resources;
                  })
      | _ -> Error (Missing_field "URI"))
