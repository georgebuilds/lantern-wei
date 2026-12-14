let accept_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

type error =
  | Tls of string
  | Connection of string
  | Handshake_rejected of { status : int; reason : string }
  | Invalid_handshake of string
  | Protocol_error of string
  | Message_too_large of { limit : int }
  | Closed of string
  | Timeout

let pp_error ppf = function
  | Tls message -> Format.fprintf ppf "TLS: %s" message
  | Connection message -> Format.fprintf ppf "connection: %s" message
  | Handshake_rejected { status; reason } ->
      Format.fprintf ppf "handshake rejected with HTTP %d: %s" status reason
  | Invalid_handshake message ->
      Format.fprintf ppf "invalid handshake: %s" message
  | Protocol_error message -> Format.fprintf ppf "protocol error: %s" message
  | Message_too_large { limit } ->
      Format.fprintf ppf "message exceeds the %d-byte limit" limit
  | Closed message -> Format.fprintf ppf "closed: %s" message
  | Timeout -> Format.fprintf ppf "timed out"

type message =
  | Text of string
  | Binary of string
  | Ping of string
  | Pong of string
  | Close of { code : int option; reason : string }

type stream = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type t = {
  stream : stream;
  reader : Eio.Buf_read.t;
  max_message_bytes : int;
  max_frame_bytes : int;
  mutable fragment : (int * Buffer.t * int) option;
  mutable close_sent : bool;
  mutable closed : bool;
  mutable released : bool;
}

let is_newline = function '\r' | '\n' -> true | _ -> false
let contains_newline text = String.exists is_newline text

let validate_uri uri =
  let scheme =
    match Uri.scheme uri with
    | Some scheme -> String.lowercase_ascii scheme
    | None -> invalid_arg "Ws.connect: the URI must be absolute"
  in
  if not (String.equal scheme "ws" || String.equal scheme "wss") then
    invalid_arg (Format.asprintf "Ws.connect: unsupported URI scheme %S" scheme);
  let ip_literal = Ws_tls.uri_ip_literal uri in
  (match Uri.host uri with
  | None -> invalid_arg "Ws.connect: the URI must have a host"
  | Some "" when ip_literal = None ->
      invalid_arg "Ws.connect: the URI must have a host"
  | Some _ -> ());
  if String.equal scheme "wss" then
    match Ws_tls.tls_host uri with
    | Ok _ -> ()
    | Error reason ->
        let endpoint =
          match Uri.host uri with
          | Some host when host <> "" -> host
          | _ -> Option.value ip_literal ~default:"wss"
        in
        invalid_arg
          (Format.asprintf "Ws.connect: WSS endpoint %s %s" endpoint reason)

let scheme uri =
  match Uri.scheme uri with
  | Some scheme -> String.lowercase_ascii scheme
  | None -> invalid_arg "Ws.connect: the URI must be absolute"

let host uri =
  let ip_literal = Ws_tls.uri_ip_literal uri in
  match Uri.host uri with
  | Some host when host <> "" -> host
  | _ -> (
      match ip_literal with
      | Some host -> host
      | None -> invalid_arg "Ws.connect: the URI must have a host")

let port uri =
  match Uri.port uri with
  | Some port -> port
  | None -> if String.equal (scheme uri) "wss" then 443 else 80

let host_header uri =
  let host = host uri in
  let port = port uri in
  let default_port = if String.equal (scheme uri) "wss" then 443 else 80 in
  let host = if String.contains host ':' then "[" ^ host ^ "]" else host in
  if port = default_port then host else host ^ ":" ^ string_of_int port

let request_target uri =
  let target = Uri.path_and_query uri in
  if String.equal target "" then "/"
  else if Char.equal target.[0] '/' then target
  else "/" ^ target

let base64_sha1 text =
  Base64.encode_string Digestif.SHA1.(to_raw_string (digest_string text))

let accept_key key = base64_sha1 (key ^ accept_guid)

let contains_token value token =
  String.split_on_char ',' value
  |> List.exists (fun part ->
      String.equal (String.lowercase_ascii (String.trim part)) token)

let is_valid_utf8 text =
  let length = String.length text in
  let byte index = Char.code (String.unsafe_get text index) in
  let continuation index = index < length && byte index land 0xC0 = 0x80 in
  let rec loop index =
    if index >= length then true
    else
      let first = byte index in
      if first < 0x80 then loop (index + 1)
      else if first >= 0xC2 && first <= 0xDF then
        continuation (index + 1) && loop (index + 2)
      else if first >= 0xE0 && first <= 0xEF then
        let second = if index + 1 < length then byte (index + 1) else -1 in
        let second_ok =
          second >= 0
          &&
          if first = 0xE0 then second >= 0xA0 && second <= 0xBF
          else if first = 0xED then second >= 0x80 && second <= 0x9F
          else second >= 0x80 && second <= 0xBF
        in
        second_ok && continuation (index + 2) && loop (index + 3)
      else if first >= 0xF0 && first <= 0xF4 then
        let second = if index + 1 < length then byte (index + 1) else -1 in
        let second_ok =
          second >= 0
          &&
          if first = 0xF0 then second >= 0x90 && second <= 0xBF
          else if first = 0xF4 then second >= 0x80 && second <= 0x8F
          else second >= 0x80 && second <= 0xBF
        in
        second_ok
        && continuation (index + 2)
        && continuation (index + 3)
        && loop (index + 4)
      else false
  in
  loop 0

let valid_close_code code =
  (code >= 1000 && code <= 1014 && code <> 1004 && code <> 1005 && code <> 1006)
  || (code >= 3000 && code <= 4999)

let io_error = function
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | End_of_file -> Closed "connection closed by peer"
  | exn -> Connection (Printexc.to_string exn)

let connect_tcp ~sw ~net host port =
  let addresses =
    try
      Ok (Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host)
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Connection (Printexc.to_string exn))
  in
  match addresses with
  | Error _ as error -> error
  | Ok addresses ->
      let rec attempt = function
        | [] -> Error (Connection "no address could be reached")
        | address :: rest -> (
            match Eio.Net.connect ~sw net address with
            | flow -> Ok (flow :> stream)
            | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
            | exception exn -> (
                match rest with
                | [] -> Error (Connection (Printexc.to_string exn))
                | _ -> attempt rest))
      in
      attempt addresses

let read_line reader =
  try Ok (Eio.Buf_read.line reader) with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | Eio.Buf_read.Buffer_limit_exceeded ->
      Error (Invalid_handshake "the response headers are too large")
  | End_of_file -> Error (Closed "connection closed during the handshake")
  | exn -> Error (Connection (Printexc.to_string exn))

let max_handshake_header_bytes = 65536

let read_handshake_response reader =
  match read_line reader with
  | Error _ as error -> error
  | Ok status_line -> (
      let initial_bytes = String.length status_line + 2 in
      if initial_bytes > max_handshake_header_bytes then
        Error (Invalid_handshake "the response headers are too large")
      else
        let parts = String.split_on_char ' ' (String.trim status_line) in
        let status =
          match parts with
          | version :: code :: _
            when String.length version >= 5
                 && String.equal (String.sub version 0 5) "HTTP/" -> (
              match int_of_string_opt code with
              | Some status -> Some status
              | None -> None)
          | _ -> None
        in
        match status with
        | None -> Error (Invalid_handshake "the status line is malformed")
        | Some status -> (
            let reason =
              match parts with
              | _ :: _ :: rest -> String.concat " " rest
              | _ -> ""
            in
            let rec headers total_bytes acc =
              match read_line reader with
              | Error _ as error -> error
              | Ok "" -> Ok (List.rev acc)
              | Ok line -> (
                  let next_bytes = total_bytes + String.length line + 2 in
                  if next_bytes > max_handshake_header_bytes then
                    Error
                      (Invalid_handshake "the response headers are too large")
                  else
                    match String.index_opt line ':' with
                    | None -> headers next_bytes acc
                    | Some index ->
                        let name =
                          String.sub line 0 index |> String.trim
                          |> String.lowercase_ascii
                        in
                        let value =
                          String.sub line (index + 1)
                            (String.length line - index - 1)
                          |> String.trim
                        in
                        headers next_bytes ((name, value) :: acc))
            in
            match headers initial_bytes [] with
            | Error _ as error -> error
            | Ok headers -> Ok (status, reason, headers)))

let check_handshake key (status, reason, headers) =
  if status <> 101 then Error (Handshake_rejected { status; reason })
  else
    let find name = List.assoc_opt name headers in
    match (find "upgrade", find "connection", find "sec-websocket-accept") with
    | Some upgrade, Some connection, Some accept
      when contains_token upgrade "websocket"
           && contains_token connection "upgrade" ->
        let expected = accept_key key in
        if String.equal (String.trim accept) expected then Ok ()
        else
          Error
            (Invalid_handshake
               "Sec-WebSocket-Accept does not match the client key")
    | _ ->
        Error
          (Invalid_handshake
             "the response is missing Upgrade, Connection, or \
              Sec-WebSocket-Accept")

let build_request uri key headers =
  List.iter
    (fun (name, value) ->
      if String.equal name "" || contains_newline name || contains_newline value
      then
        invalid_arg
          "Ws.connect: a handshake header name or value contains a newline")
    headers;
  let lines =
    [
      Format.asprintf "GET %s HTTP/1.1" (request_target uri);
      "Host: " ^ host_header uri;
      "Upgrade: websocket";
      "Connection: Upgrade";
      "Sec-WebSocket-Key: " ^ key;
      "Sec-WebSocket-Version: 13";
    ]
    @ List.map (fun (name, value) -> name ^ ": " ^ value) headers
  in
  String.concat "\r\n" lines ^ "\r\n\r\n"

let with_timeout clock timeout action =
  match timeout with
  | None -> action ()
  | Some seconds -> (
      match Eio.Time.with_timeout clock seconds (fun () -> Ok (action ())) with
      | Ok result -> result
      | Error `Timeout -> Error Timeout)

let close_stream stream =
  Eio.Cancel.protect (fun () -> try Eio.Flow.close stream with _ -> ())

let open_stream ~sw ~net ?https uri =
  let scheme = scheme uri in
  let connect_tls https =
    match connect_tcp ~sw ~net (host uri) (port uri) with
    | Error _ as error -> error
    | Ok raw -> (
        try Ok (Ws_tls.client_of_flow https uri raw :> stream) with
        | Eio.Cancel.Cancelled _ as exn ->
            close_stream raw;
            raise exn
        | (Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _) as exn ->
            close_stream raw;
            Error (Tls (Printexc.to_string exn))
        | exn ->
            close_stream raw;
            Error (Tls (Printexc.to_string exn)))
  in
  if String.equal scheme "wss" then
    match https with
    | Some https -> connect_tls https
    | None -> (
        match Ws_tls.default_client () with
        | Error message -> Error (Tls message)
        | Ok https -> connect_tls https)
  else connect_tcp ~sw ~net (host uri) (port uri)

let establish ~sw ~net ?https ~headers ~max_message_bytes ~max_frame_bytes uri =
  match open_stream ~sw ~net ?https uri with
  | Error _ as error -> error
  | Ok stream -> (
      try
        let key = Base64.encode_string (Mirage_crypto_rng.generate 16) in
        let request = build_request uri key headers in
        Eio.Flow.copy_string request stream;
        let reader = Eio.Buf_read.of_flow ~max_size:65536 stream in
        match read_handshake_response reader with
        | Error error ->
            close_stream stream;
            Error error
        | Ok response -> (
            match check_handshake key response with
            | Error error ->
                close_stream stream;
                Error error
            | Ok () ->
                Ok
                  {
                    stream;
                    reader;
                    max_message_bytes;
                    max_frame_bytes;
                    fragment = None;
                    close_sent = false;
                    closed = false;
                    released = false;
                  })
      with
      | Invalid_argument _ as exn ->
          close_stream stream;
          raise exn
      | exn ->
          close_stream stream;
          Error (io_error exn))

let connect ~sw ~net ~clock ?https ?(headers = []) ?timeout_s
    ?(max_message_bytes = 16 * 1024 * 1024)
    ?(max_frame_bytes = 16 * 1024 * 1024) uri =
  validate_uri uri;
  if max_message_bytes <= 0 then
    invalid_arg "Ws.connect: max_message_bytes must be positive";
  if max_frame_bytes <= 0 then
    invalid_arg "Ws.connect: max_frame_bytes must be positive";
  (match timeout_s with
  | Some seconds when (not (Float.is_finite seconds)) || seconds <= 0. ->
      invalid_arg "Ws.connect: timeout_s must be positive"
  | _ -> ());
  Ws_tls.ensure_rng ();
  with_timeout clock timeout_s (fun () ->
      establish ~sw ~net ?https ~headers ~max_message_bytes ~max_frame_bytes uri)

let read_chunk_limit = 65536

let read_exact connection count =
  try
    if count = 0 then Ok ""
    else if count <= read_chunk_limit then
      Ok (Eio.Buf_read.take count connection.reader)
    else
      let buffer = Bytes.create count in
      let rec loop offset remaining =
        if remaining = 0 then Ok (Bytes.unsafe_to_string buffer)
        else
          let step = min read_chunk_limit remaining in
          let chunk = Eio.Buf_read.take step connection.reader in
          Bytes.blit_string chunk 0 buffer offset step;
          loop (offset + step) (remaining - step)
      in
      loop 0 count
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | Eio.Buf_read.Buffer_limit_exceeded ->
      Error (Message_too_large { limit = connection.max_frame_bytes })
  | End_of_file -> Error (Closed "connection closed by peer")
  | exn -> Error (Connection (Printexc.to_string exn))

let read_length connection first =
  if first < 126 then Ok first
  else if first = 126 then
    match read_exact connection 2 with
    | Error _ as error -> error
    | Ok bytes ->
        let value = (Char.code bytes.[0] lsl 8) lor Char.code bytes.[1] in
        if value < 126 then
          Error (Protocol_error "a 16-bit length encodes a value below 126")
        else Ok value
  else
    match read_exact connection 8 with
    | Error _ as error -> error
    | Ok bytes ->
        let length = ref 0L in
        let valid = ref true in
        for index = 0 to 7 do
          let byte = Char.code bytes.[index] in
          if index = 0 && byte land 0x80 <> 0 then valid := false;
          length := Int64.logor (Int64.shift_left !length 8) (Int64.of_int byte)
        done;
        if not !valid then
          Error (Protocol_error "a 64-bit frame length has the high bit set")
        else if
          Int64.compare !length (Int64.of_int connection.max_frame_bytes) > 0
        then Error (Message_too_large { limit = connection.max_frame_bytes })
        else if Int64.compare !length 0xffffL <= 0 then
          Error
            (Protocol_error "a 64-bit length encodes a value at or below 65535")
        else Ok (Int64.to_int !length)

type frame = { fin : bool; opcode : int; payload : string }

let read_frame connection =
  match read_exact connection 2 with
  | Error _ as error -> error
  | Ok header -> (
      let first = Char.code header.[0] and second = Char.code header.[1] in
      let fin = first land 0x80 <> 0 in
      let opcode = first land 0x0F in
      if first land 0x70 <> 0 then
        Error (Protocol_error "reserved frame bits are set")
      else if second land 0x80 <> 0 then
        Error (Protocol_error "a server frame is masked")
      else
        match read_length connection (second land 0x7F) with
        | Error _ as error -> error
        | Ok length -> (
            if length > connection.max_frame_bytes then
              Error (Message_too_large { limit = connection.max_frame_bytes })
            else if opcode < 0x8 && length > connection.max_message_bytes then
              Error (Message_too_large { limit = connection.max_message_bytes })
            else if opcode >= 0x8 && ((not fin) || length > 125) then
              Error
                (Protocol_error
                   "a control frame is fragmented or has an oversized payload")
            else
              match read_exact connection length with
              | Error _ as error -> error
              | Ok payload -> Ok { fin; opcode; payload }))

let send_frame connection ~opcode ~fin payload =
  if connection.closed && opcode <> 0x8 then
    Error (Closed "the connection is closed")
  else if connection.close_sent then Error (Closed "a close frame was sent")
  else if opcode < 0x8 && String.length payload > connection.max_message_bytes
  then Error (Message_too_large { limit = connection.max_message_bytes })
  else if String.length payload > connection.max_frame_bytes then
    Error (Message_too_large { limit = connection.max_frame_bytes })
  else
    let length = String.length payload in
    let length_bytes =
      if length < 126 then 0 else if length <= 0xFFFF then 2 else 8
    in
    let header_length = 2 + length_bytes + 4 in
    let frame = Bytes.create (header_length + length) in
    Bytes.set frame 0 (Char.chr ((if fin then 0x80 else 0) lor opcode));
    Bytes.set frame 1
      (Char.chr
         (0x80
         lor
         if length < 126 then length else if length <= 0xFFFF then 126 else 127
         ));
    (if length_bytes = 2 then (
       let value = length in
       Bytes.set frame 2 (Char.chr ((value lsr 8) land 0xFF));
       Bytes.set frame 3 (Char.chr (value land 0xFF)))
     else if length_bytes = 8 then
       let value = Int64.of_int length in
       for index = 0 to 7 do
         let shift = (7 - index) * 8 in
         let byte =
           Int64.(to_int (logand (shift_right_logical value shift) 0xFFL))
         in
         Bytes.set frame (2 + index) (Char.chr byte)
       done);
    let mask = Mirage_crypto_rng.generate 4 in
    let mask_offset = 2 + length_bytes in
    Bytes.blit_string mask 0 frame mask_offset 4;
    for index = 0 to length - 1 do
      Bytes.set frame (header_length + index)
        (Char.chr (Char.code payload.[index] lxor Char.code mask.[index mod 4]))
    done;
    try
      Eio.Flow.copy_string (Bytes.unsafe_to_string frame) connection.stream;
      Ok ()
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (io_error exn)

let send_text connection text =
  if not (is_valid_utf8 text) then
    Error (Protocol_error "a text frame must contain valid UTF-8")
  else send_frame connection ~opcode:0x1 ~fin:true text

let send_binary connection bytes =
  send_frame connection ~opcode:0x2 ~fin:true bytes

let close_payload code reason =
  let bytes = Bytes.make (2 + String.length reason) '\000' in
  Bytes.set bytes 0 (Char.chr ((code lsr 8) land 0xFF));
  Bytes.set bytes 1 (Char.chr (code land 0xFF));
  Bytes.blit_string reason 0 bytes 2 (String.length reason);
  Bytes.unsafe_to_string bytes

let close connection ?(code = 1000) ?(reason = "") () =
  if not (valid_close_code code) then
    invalid_arg "Ws.close: the close code is not allowed on the wire"
  else if String.length reason > 123 then
    invalid_arg "Ws.close: the close reason is longer than 123 bytes"
  else if not (is_valid_utf8 reason) then
    invalid_arg "Ws.close: the close reason is not valid UTF-8"
  else if connection.close_sent then Ok ()
  else
    match
      send_frame connection ~opcode:0x8 ~fin:true (close_payload code reason)
    with
    | Error _ as error -> error
    | Ok () ->
        connection.close_sent <- true;
        Ok ()

let parse_close payload =
  match String.length payload with
  | 0 -> Ok (None, "")
  | 1 -> Error (Protocol_error "a close frame has a one-byte payload")
  | length ->
      let code = (Char.code payload.[0] lsl 8) lor Char.code payload.[1] in
      if not (valid_close_code code) then
        Error
          (Protocol_error
             (Format.asprintf "the close code %d is not allowed on the wire"
                code))
      else
        let reason = String.sub payload 2 (length - 2) in
        if is_valid_utf8 reason then Ok (Some code, reason)
        else Error (Protocol_error "the close reason is not valid UTF-8")

let rec recv connection =
  if connection.closed then Error (Closed "the connection is closed")
  else
    match read_frame connection with
    | Error _ as error ->
        connection.closed <- true;
        error
    | Ok frame -> (
        match frame.opcode with
        | 0x8 -> (
            match parse_close frame.payload with
            | Error _ as error ->
                connection.closed <- true;
                error
            | Ok (code, reason) ->
                connection.closed <- true;
                Ok (Close { code; reason }))
        | 0x9 -> (
            match send_frame connection ~opcode:0xA ~fin:true frame.payload with
            | Error _ as error -> error
            | Ok () -> Ok (Ping frame.payload))
        | 0xA -> Ok (Pong frame.payload)
        | 0x1 | 0x2 ->
            if connection.fragment <> None then (
              connection.closed <- true;
              Error
                (Protocol_error
                   "a data frame arrived while a fragmented message is open"))
            else if not frame.fin then (
              let buffer = Buffer.create (String.length frame.payload) in
              Buffer.add_string buffer frame.payload;
              connection.fragment <-
                Some (frame.opcode, buffer, String.length frame.payload);
              recv connection)
            else if frame.opcode = 0x1 && not (is_valid_utf8 frame.payload) then (
              connection.closed <- true;
              Error (Protocol_error "a text frame is not valid UTF-8"))
            else if frame.opcode = 0x1 then Ok (Text frame.payload)
            else Ok (Binary frame.payload)
        | 0x0 -> (
            match connection.fragment with
            | None ->
                connection.closed <- true;
                Error
                  (Protocol_error
                     "a continuation frame arrived without an open message")
            | Some (opcode, buffer, size) ->
                let total = size + String.length frame.payload in
                if total > connection.max_message_bytes then (
                  connection.fragment <- None;
                  connection.closed <- true;
                  Error
                    (Message_too_large { limit = connection.max_message_bytes }))
                else (
                  Buffer.add_string buffer frame.payload;
                  if not frame.fin then (
                    connection.fragment <- Some (opcode, buffer, total);
                    recv connection)
                  else (
                    connection.fragment <- None;
                    let message = Buffer.contents buffer in
                    if opcode = 0x1 && not (is_valid_utf8 message) then (
                      connection.closed <- true;
                      Error (Protocol_error "a text message is not valid UTF-8"))
                    else if opcode = 0x1 then Ok (Text message)
                    else Ok (Binary message))))
        | _ ->
            connection.closed <- true;
            Error
              (Protocol_error
                 (Format.asprintf "unknown opcode 0x%x" frame.opcode)))

let release connection =
  if not connection.released then (
    connection.released <- true;
    try Eio.Flow.close connection.stream with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | _ -> ())
