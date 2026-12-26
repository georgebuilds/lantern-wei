module Ws = Wei_eio_ws.Ws

let accept_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let base64_sha1 text =
  Base64.encode_string Digestif.SHA1.(to_raw_string (digest_string text))

let failf format =
  Format.kasprintf (fun message -> Alcotest.fail message) format

type frame = {
  fin : bool;
  opcode : int;
  masked : bool;
  mask : string;
  payload : string;
}

type handshake = { request_line : string; headers : (string * string) list }

let read_line reader =
  try Eio.Buf_read.line reader
  with End_of_file -> failf "the client closed during the handshake"

let read_handshake reader =
  let request_line = read_line reader in
  let rec headers acc =
    let line = read_line reader in
    if String.equal line "" then List.rev acc
    else
      match String.index_opt line ':' with
      | None -> headers acc
      | Some index ->
          let name =
            String.sub line 0 index |> String.trim |> String.lowercase_ascii
          in
          let value =
            String.sub line (index + 1) (String.length line - index - 1)
            |> String.trim
          in
          headers ((name, value) :: acc)
  in
  { request_line; headers = headers [] }

let header name handshake =
  List.assoc_opt (String.lowercase_ascii name) handshake.headers

let write_response flow status_line headers =
  let text =
    status_line ^ "\r\n"
    ^ String.concat ""
        (List.map (fun (name, value) -> name ^ ": " ^ value ^ "\r\n") headers)
    ^ "\r\n"
  in
  Eio.Flow.copy_string text flow

let accept_handshake flow reader =
  let handshake = read_handshake reader in
  let key =
    match header "sec-websocket-key" handshake with
    | Some key -> key
    | None -> failf "the handshake has no Sec-WebSocket-Key"
  in
  write_response flow "HTTP/1.1 101 Switching Protocols"
    [
      ("Upgrade", "websocket");
      ("Connection", "Upgrade");
      ("Sec-WebSocket-Accept", base64_sha1 (key ^ accept_guid));
    ];
  (handshake, key)

let read_exact reader count = Eio.Buf_read.take count reader

let read_uint16 reader =
  let bytes = read_exact reader 2 in
  (Char.code bytes.[0] lsl 8) lor Char.code bytes.[1]

let read_uint64 reader =
  let bytes = read_exact reader 8 in
  let value = ref 0L in
  for index = 0 to 7 do
    value :=
      Int64.logor
        (Int64.shift_left !value 8)
        (Int64.of_int (Char.code bytes.[index]))
  done;
  Int64.to_int !value

let unmask payload mask =
  String.init (String.length payload) (fun index ->
      Char.chr (Char.code payload.[index] lxor Char.code mask.[index mod 4]))

let read_frame reader =
  let header = read_exact reader 2 in
  let first = Char.code header.[0] and second = Char.code header.[1] in
  let fin = first land 0x80 <> 0 in
  let opcode = first land 0x0F in
  let masked = second land 0x80 <> 0 in
  let length =
    match second land 0x7F with
    | 126 -> read_uint16 reader
    | 127 -> read_uint64 reader
    | length -> length
  in
  let mask = if masked then read_exact reader 4 else "" in
  let payload = read_exact reader length in
  let payload = if masked then unmask payload mask else payload in
  { fin; opcode; masked; mask; payload }

let write_frame flow ~fin ~opcode payload =
  let length = String.length payload in
  let length_bytes =
    if length < 126 then 0 else if length <= 0xFFFF then 2 else 8
  in
  let header_length = 2 + length_bytes in
  let header = Bytes.create header_length in
  Bytes.set header 0 (Char.chr ((if fin then 0x80 else 0) lor opcode));
  Bytes.set header 1
    (Char.chr
       (if length < 126 then length else if length <= 0xFFFF then 126 else 127));
  (if length_bytes = 2 then (
     Bytes.set header 2 (Char.chr ((length lsr 8) land 0xFF));
     Bytes.set header 3 (Char.chr (length land 0xFF)))
   else if length_bytes = 8 then
     let value = Int64.of_int length in
     for index = 0 to 7 do
       let shift = (7 - index) * 8 in
       let byte =
         Int64.(to_int (logand (shift_right_logical value shift) 0xFFL))
       in
       Bytes.set header (2 + index) (Char.chr byte)
     done);
  Eio.Flow.copy_string (Bytes.unsafe_to_string header) flow;
  Eio.Flow.copy_string payload flow

let close_payload code reason =
  let bytes = Bytes.make (2 + String.length reason) '\000' in
  Bytes.set bytes 0 (Char.chr ((code lsr 8) land 0xFF));
  Bytes.set bytes 1 (Char.chr (code land 0xFF));
  Bytes.blit_string reason 0 bytes 2 (String.length reason);
  Bytes.unsafe_to_string bytes

let with_server env handler action =
  Eio.Switch.run @@ fun sw ->
  let listener =
    Eio.Net.listen ~sw ~backlog:5 env#net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | _ -> Alcotest.fail "the test listener is not TCP"
  in
  let errors = ref [] in
  let record exn =
    match exn with
    | Eio.Cancel.Cancelled _ -> ()
    | _ -> errors := exn :: !errors
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server
        ~on_error:(fun exn -> record exn)
        listener
        (fun flow _address ->
          try handler flow with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> record exn));
  let result = action ~sw ("ws://127.0.0.1:" ^ string_of_int port ^ "/") in
  Eio.Fiber.yield ();
  match !errors with [] -> result | exn :: _ -> raise exn

let connect env ~sw uri =
  match Ws.connect ~sw ~net:env#net ~clock:env#clock (Uri.of_string uri) with
  | Ok connection -> connection
  | Error error -> failf "connect failed: %a" Ws.pp_error error

let wait_until clock predicate =
  let rec loop remaining =
    if predicate () then true
    else if remaining <= 0 then false
    else (
      Eio.Time.sleep clock 0.01;
      loop (remaining - 1))
  in
  loop 200

let check_error expected = function
  | Error error -> expected error
  | Ok _ -> Alcotest.fail "the operation should have failed"

let test_handshake_accept_and_mask env =
  let captured = ref None in
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let handshake, key = accept_handshake flow reader in
      let frame = read_frame reader in
      captured := Some (handshake, key, frame);
      write_frame flow ~fin:true ~opcode:0x1 "world")
    (fun ~sw uri ->
      let connection = connect env ~sw uri in
      (match Ws.send_text connection "hello" with
      | Ok () -> ()
      | Error error -> failf "send failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Text "world") -> ()
      | Ok _ -> Alcotest.fail "the client did not receive the text message"
      | Error error -> failf "receive failed: %a" Ws.pp_error error);
      Ws.release connection;
      match !captured with
      | None -> Alcotest.fail "the server did not capture the handshake"
      | Some (handshake, key, frame) -> (
          Alcotest.(check string)
            "request line" "GET / HTTP/1.1" handshake.request_line;
          Alcotest.(check int) "key bytes" 24 (String.length key);
          Alcotest.(check bool) "client frame is masked" true frame.masked;
          Alcotest.(check int) "mask length" 4 (String.length frame.mask);
          Alcotest.(check int) "opcode" 0x1 frame.opcode;
          Alcotest.(check bool) "fin" true frame.fin;
          Alcotest.(check string) "payload" "hello" frame.payload;
          match header "upgrade" handshake with
          | Some value ->
              Alcotest.(check bool)
                "upgrade token" true
                (String.lowercase_ascii value = "websocket")
          | None -> Alcotest.fail "the handshake has no Upgrade header"))

let test_handshake_reject env =
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      ignore (read_handshake reader);
      write_response flow "HTTP/1.1 403 Forbidden" [ ("Content-Length", "0") ])
    (fun ~sw uri ->
      match
        Ws.connect ~sw ~net:env#net ~clock:env#clock (Uri.of_string uri)
      with
      | Error (Ws.Handshake_rejected { status = 403; _ }) -> ()
      | Error error -> failf "unexpected error: %a" Ws.pp_error error
      | Ok connection ->
          Ws.release connection;
          Alcotest.fail "a 403 handshake should fail")

let test_handshake_bad_accept env =
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      ignore (read_handshake reader);
      write_response flow "HTTP/1.1 101 Switching Protocols"
        [
          ("Upgrade", "websocket");
          ("Connection", "Upgrade");
          ("Sec-WebSocket-Accept", "not-the-right-value");
        ])
    (fun ~sw uri ->
      match
        Ws.connect ~sw ~net:env#net ~clock:env#clock (Uri.of_string uri)
      with
      | Error (Ws.Invalid_handshake _) -> ()
      | Error error -> failf "unexpected error: %a" Ws.pp_error error
      | Ok connection ->
          Ws.release connection;
          Alcotest.fail "a bad accept value should fail")

let test_fragmentation_and_ping env =
  let pong = ref None in
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let _handshake, _key = accept_handshake flow reader in
      let frame = read_frame reader in
      Alcotest.(check string) "client greeting" "go" frame.payload;
      write_frame flow ~fin:false ~opcode:0x1 "Hel";
      write_frame flow ~fin:true ~opcode:0x9 "ping";
      write_frame flow ~fin:true ~opcode:0x0 "lo";
      pong := Some (read_frame reader);
      write_frame flow ~fin:true ~opcode:0x2 "bin";
      write_frame flow ~fin:false ~opcode:0x2 "a";
      write_frame flow ~fin:true ~opcode:0x0 "b")
    (fun ~sw uri ->
      let connection = connect env ~sw uri in
      (match Ws.send_text connection "go" with
      | Ok () -> ()
      | Error error -> failf "send failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Ping "ping") -> ()
      | Ok _ -> Alcotest.fail "the client did not report the ping"
      | Error error -> failf "ping failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Text "Hello") -> ()
      | Ok _ -> Alcotest.fail "the fragmented text message was not reassembled"
      | Error error -> failf "text failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Binary "bin") -> ()
      | Ok _ -> Alcotest.fail "the binary message was not received"
      | Error error -> failf "binary failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Binary "ab") -> ()
      | Ok _ ->
          Alcotest.fail "the fragmented binary message was not reassembled"
      | Error error -> failf "binary failed: %a" Ws.pp_error error);
      Ws.release connection;
      match !pong with
      | None -> Alcotest.fail "the server did not receive a pong"
      | Some pong ->
          Alcotest.(check int) "pong opcode" 0xA pong.opcode;
          Alcotest.(check bool) "pong is masked" true pong.masked;
          Alcotest.(check string) "pong payload" "ping" pong.payload)

let test_close_handshake env =
  let reply = ref None in
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let _handshake, _key = accept_handshake flow reader in
      let frame = read_frame reader in
      Alcotest.(check string) "client greeting" "go" frame.payload;
      write_frame flow ~fin:true ~opcode:0x8 (close_payload 1001 "going");
      reply := Some (read_frame reader))
    (fun ~sw uri ->
      let connection = connect env ~sw uri in
      (match Ws.send_text connection "go" with
      | Ok () -> ()
      | Error error -> failf "send failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Close { code = Some 1001; reason = "going" }) -> ()
      | Ok _ -> Alcotest.fail "the close frame was not received"
      | Error error -> failf "close failed: %a" Ws.pp_error error);
      (match Ws.close connection ~code:1000 ~reason:"bye" () with
      | Ok () -> ()
      | Error error -> failf "sending a close failed: %a" Ws.pp_error error);
      Ws.release connection;
      if not (wait_until env#clock (fun () -> !reply <> None)) then
        Alcotest.fail "the server did not receive the close reply";
      match !reply with
      | None -> Alcotest.fail "the server did not receive the close reply"
      | Some frame ->
          Alcotest.(check int) "close opcode" 0x8 frame.opcode;
          Alcotest.(check bool) "close is masked" true frame.masked;
          Alcotest.(check string)
            "close payload" (close_payload 1000 "bye") frame.payload)

let test_oversized_frame env =
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let _handshake, _key = accept_handshake flow reader in
      ignore (read_frame reader);
      write_frame flow ~fin:true ~opcode:0x1 (String.make 9 'x'))
    (fun ~sw uri ->
      match
        Ws.connect ~sw ~net:env#net ~clock:env#clock ~max_frame_bytes:8
          (Uri.of_string uri)
      with
      | Error error -> failf "connect failed: %a" Ws.pp_error error
      | Ok connection ->
          (match Ws.send_text connection "go" with
          | Ok () -> ()
          | Error error -> failf "send failed: %a" Ws.pp_error error);
          check_error
            (function
              | Ws.Message_too_large { limit = 8 } -> ()
              | error -> failf "unexpected error: %a" Ws.pp_error error)
            (Ws.recv connection);
          Ws.release connection)

let test_oversized_message env =
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let _handshake, _key = accept_handshake flow reader in
      ignore (read_frame reader);
      write_frame flow ~fin:false ~opcode:0x1 "12345";
      write_frame flow ~fin:true ~opcode:0x0 "6789")
    (fun ~sw uri ->
      match
        Ws.connect ~sw ~net:env#net ~clock:env#clock ~max_message_bytes:8
          (Uri.of_string uri)
      with
      | Error error -> failf "connect failed: %a" Ws.pp_error error
      | Ok connection ->
          (match Ws.send_text connection "go" with
          | Ok () -> ()
          | Error error -> failf "send failed: %a" Ws.pp_error error);
          check_error
            (function
              | Ws.Message_too_large { limit = 8 } -> ()
              | error -> failf "unexpected error: %a" Ws.pp_error error)
            (Ws.recv connection);
          Ws.release connection)

let test_masks_are_not_predictable env =
  let masks = ref [] in
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let _handshake, _key = accept_handshake flow reader in
      ignore (read_frame reader);
      let frames = List.init 32 (fun _ -> read_frame reader) in
      masks := List.map (fun frame -> frame.mask) frames;
      List.iter
        (fun frame ->
          Alcotest.(check bool) "every client frame is masked" true frame.masked;
          Alcotest.(check string) "payload" "same" frame.payload)
        frames;
      write_frame flow ~fin:true ~opcode:0x1 "done")
    (fun ~sw uri ->
      let connection = connect env ~sw uri in
      (match Ws.send_text connection "go" with
      | Ok () -> ()
      | Error error -> failf "send failed: %a" Ws.pp_error error);
      for _ = 1 to 32 do
        match Ws.send_text connection "same" with
        | Ok () -> ()
        | Error error -> failf "send failed: %a" Ws.pp_error error
      done;
      (match Ws.recv connection with
      | Ok (Ws.Text "done") -> ()
      | Ok _ -> Alcotest.fail "the server did not finish the mask test"
      | Error error -> failf "receive failed: %a" Ws.pp_error error);
      Ws.release connection;
      let masks = !masks in
      Alcotest.(check int) "masked frames" 32 (List.length masks);
      let distinct = List.sort_uniq String.compare masks in
      Alcotest.(check bool)
        "masks are not repeated" true
        (List.length distinct >= 30);
      Alcotest.(check bool)
        "masks are not zero" true
        (not (List.exists (fun mask -> mask = "\000\000\000\000") masks)))

let test_large_frame_above_64k env =
  let payload = String.make 100_000 'z' in
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let _handshake, _key = accept_handshake flow reader in
      ignore (read_frame reader);
      write_frame flow ~fin:true ~opcode:0x1 payload)
    (fun ~sw uri ->
      let connection = connect env ~sw uri in
      (match Ws.send_text connection "go" with
      | Ok () -> ()
      | Error error -> failf "send failed: %a" Ws.pp_error error);
      (match Ws.recv connection with
      | Ok (Ws.Text received) ->
          Alcotest.(check int)
            "100 KB frame length" 100_000 (String.length received);
          Alcotest.(check bool)
            "100 KB frame matches" true
            (String.equal payload received)
      | Ok _ -> Alcotest.fail "unexpected frame type"
      | Error error -> failf "large frame failed: %a" Ws.pp_error error);
      Ws.release connection)

let test_wss_ip_literal env =
  let check uri host =
    match
      Eio.Switch.run (fun sw ->
          Ws.connect ~sw ~net:env#net ~clock:env#clock (Uri.of_string uri))
    with
    | exception Invalid_argument message ->
        let expected = "IP literal host " ^ host in
        let found =
          let needle = expected in
          let needle_length = String.length needle in
          let rec search index =
            if index + needle_length > String.length message then false
            else if String.equal (String.sub message index needle_length) needle
            then true
            else search (index + 1)
          in
          needle_length = 0 || search 0
        in
        Alcotest.(check bool) (uri ^ " names the host") true found
    | _ -> Alcotest.failf "%s was accepted" uri
  in
  let check_invalid uri =
    match
      Eio.Switch.run (fun sw ->
          Ws.connect ~sw ~net:env#net ~clock:env#clock (Uri.of_string uri))
    with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.failf "%s was accepted" uri
  in
  check "wss://127.0.0.1/rpc" "127.0.0.1";
  check "wss://[2001:db8::1]/rpc" "2001:db8::1";
  check_invalid "wss://127.0.0.1./rpc";
  check_invalid "wss://2130706433/rpc";
  check_invalid "wss://0x7f000001/rpc";
  check_invalid "wss://rpc_node.internal/rpc";
  List.iter
    (fun timeout_s ->
      match
        Eio.Switch.run (fun sw ->
            Ws.connect ~sw ~net:env#net ~clock:env#clock ~timeout_s
              (Uri.of_string "ws://127.0.0.1:1/rpc"))
      with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail "non-finite or non-positive timeout_s was accepted")
    [ Float.nan; Float.infinity; Float.neg_infinity; 0.0; -1.0 ]

let test_handshake_oversized_headers env =
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      ignore (read_handshake reader);
      let line = "X-Pad: " ^ String.make 1000 'a' ^ "\r\n" in
      try
        Eio.Flow.copy_string "HTTP/1.1 101 Switching Protocols\r\n" flow;
        for _ = 1 to 80 do
          Eio.Flow.copy_string line flow
        done;
        Eio.Flow.copy_string "\r\n" flow
      with _ -> ())
    (fun ~sw uri ->
      match
        Ws.connect ~sw ~net:env#net ~clock:env#clock (Uri.of_string uri)
      with
      | Error (Ws.Invalid_handshake _) -> ()
      | Error error -> failf "unexpected error: %a" Ws.pp_error error
      | Ok connection ->
          Ws.release connection;
          Alcotest.fail "oversized cumulative handshake headers should fail")

let test_handshake_timeout_closes_socket env =
  let peer_closed = ref false in
  with_server env
    (fun flow ->
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      ignore (read_handshake reader);
      (try ignore (Eio.Buf_read.any_char reader) with End_of_file | _ -> ());
      peer_closed := true)
    (fun ~sw uri ->
      (match
         Ws.connect ~sw ~net:env#net ~clock:env#clock ~timeout_s:0.05
           (Uri.of_string uri)
       with
      | Error Ws.Timeout -> ()
      | Error error -> failf "unexpected error: %a" Ws.pp_error error
      | Ok connection ->
          Ws.release connection;
          Alcotest.fail "stalled handshake should time out");
      Alcotest.(check bool)
        "timed-out handshake closes client socket while outer switch stays open"
        true
        (wait_until env#clock (fun () -> !peer_closed)))

let () =
  Eio_main.run @@ fun env ->
  Alcotest.run "wei_eio_ws"
    [
      ( "websocket",
        [
          Alcotest.test_case "handshake accept and mask" `Quick (fun () ->
              test_handshake_accept_and_mask env);
          Alcotest.test_case "handshake reject" `Quick (fun () ->
              test_handshake_reject env);
          Alcotest.test_case "handshake bad accept" `Quick (fun () ->
              test_handshake_bad_accept env);
          Alcotest.test_case "fragmentation and ping" `Quick (fun () ->
              test_fragmentation_and_ping env);
          Alcotest.test_case "close handshake" `Quick (fun () ->
              test_close_handshake env);
          Alcotest.test_case "oversized frame" `Quick (fun () ->
              test_oversized_frame env);
          Alcotest.test_case "oversized message" `Quick (fun () ->
              test_oversized_message env);
          Alcotest.test_case "mask unpredictability" `Quick (fun () ->
              test_masks_are_not_predictable env);
          Alcotest.test_case "large frame above 64 KiB" `Quick (fun () ->
              test_large_frame_above_64k env);
          Alcotest.test_case "wss IP literal" `Quick (fun () ->
              test_wss_ip_literal env);
          Alcotest.test_case "handshake oversized headers" `Quick (fun () ->
              test_handshake_oversized_headers env);
          Alcotest.test_case "handshake timeout closes socket" `Quick (fun () ->
              test_handshake_timeout_closes_socket env);
        ] );
    ]
