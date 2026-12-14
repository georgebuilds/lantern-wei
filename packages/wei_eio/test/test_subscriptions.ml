open Wei

let accept_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let base64_sha1 text =
  Base64.encode_string Digestif.SHA1.(to_raw_string (digest_string text))

let failf format =
  Format.kasprintf (fun message -> Alcotest.fail message) format

let hash_of_int number =
  match Hash.of_hex ("0x" ^ Z.format "%064x" (Z.of_int number)) with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

let zero_hash =
  match Hash.of_hex ("0x" ^ String.make 64 '0') with
  | Ok hash -> hash
  | Error _ -> Alcotest.fail "invalid zero hash"

type block = { number : Z.t; hash : Hash.t; parent : Hash.t; logs : Log.t list }

let header block =
  {
    Block.number = block.number;
    hash = block.hash;
    parent_hash = block.parent;
    timestamp = Z.zero;
    gas_limit = Z.of_int 30_000_000;
    gas_used = Z.zero;
    base_fee_per_gas = None;
    miner = Address.zero;
    state_root = block.hash;
    transactions_root = block.hash;
    receipts_root = block.hash;
    logs_bloom = String.make 256 '\000';
    difficulty = U256.zero;
    mix_hash = block.hash;
    nonce = String.make 8 '\000';
    extra_data = "";
    size = None;
    total_difficulty = None;
    blob_gas_used = None;
    excess_blob_gas = None;
    parent_beacon_block_root = None;
    requests_hash = None;
    withdrawals_root = None;
  }

let as_block block = { Block.header = header block; transaction_hashes = [] }

let make_block ?(logs = []) ~number ~parent () =
  { number = Z.of_int number; hash = hash_of_int number; parent; logs }

let make_log ~block log_index =
  {
    Log.address = Address.zero;
    topics = [];
    data = "";
    block_number = block.number;
    block_hash = block.hash;
    transaction_hash = block.hash;
    transaction_index = Z.zero;
    log_index = Z.of_int log_index;
    removed = false;
  }

let request_field body name =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let request_id body =
  match request_field body "id" with Some id -> id | None -> `Null

let request_method body =
  match request_field body "method" with
  | Some (`String method_) -> method_
  | _ -> Alcotest.fail "the mock received a request without a method"

let request_params body =
  match request_field body "params" with
  | Some (`List params) -> params
  | _ -> []

let quantity text =
  match Hex.decode_quantity text with
  | Ok value -> value
  | Error error -> Alcotest.failf "invalid quantity: %a" Hex.pp_error error

let result body value =
  `Assoc
    [ ("jsonrpc", `String "2.0"); ("id", request_id body); ("result", value) ]
  |> Yojson.Safe.to_string

let find_by_number chain number =
  List.find_opt (fun block -> Z.equal block.number number) !chain

let find_by_hash chain hash =
  List.find_opt (fun block -> Hash.equal block.hash hash) !chain

let transport ?(on_block_request = fun () -> ()) ?head chain =
  Wei_eio.Transport.of_fun ~name:"chain" (fun body ->
      Ok
        (match request_method body with
        | "eth_chainId" -> result body (`String "0x1")
        | "eth_blockNumber" ->
            let head =
              match head with
              | Some head -> head ()
              | None -> (
                  match !chain with
                  | [] -> Z.zero
                  | blocks -> (List.hd (List.rev blocks)).number)
            in
            result body (`String (Hex.encode_quantity head))
        | "eth_getBlockByNumber" -> (
            on_block_request ();
            match request_params body with
            | `String tag :: _ -> (
                let number =
                  match Block.decode_tag tag with
                  | Ok (Block.Number number) -> number
                  | Ok Block.Earliest -> Z.zero
                  | _ -> Z.zero
                in
                match find_by_number chain number with
                | Some block -> result body (Block.to_json (as_block block))
                | None -> result body `Null)
            | _ -> result body `Null)
        | "eth_getBlockByHash" -> (
            match request_params body with
            | `String text :: _ -> (
                match Hash.of_hex text with
                | Error _ -> result body `Null
                | Ok hash -> (
                    match find_by_hash chain hash with
                    | Some block -> result body (Block.to_json (as_block block))
                    | None -> result body `Null))
            | _ -> result body `Null)
        | "eth_getLogs" -> (
            match request_params body with
            | `Assoc fields :: _ ->
                let from_block =
                  match List.assoc_opt "fromBlock" fields with
                  | Some (`String text) -> quantity text
                  | _ -> Z.zero
                in
                let to_block =
                  match List.assoc_opt "toBlock" fields with
                  | Some (`String text) -> quantity text
                  | _ -> from_block
                in
                let logs =
                  List.concat_map
                    (fun block ->
                      if
                        Z.compare block.number from_block >= 0
                        && Z.compare block.number to_block <= 0
                      then block.logs
                      else [])
                    !chain
                in
                result body (`List (List.map Log.to_json logs))
            | _ -> result body (`List []))
        | method_ -> Alcotest.failf "unexpected method %s" method_))

(* The fake WebSocket server. *)

type outbound = Text of string | Kill
type connection = { outbound : outbound Eio.Stream.t; subscription_id : string }

type server = {
  mutable connections : int;
  mutable current : connection option;
  mutable subscribes : string list;
  mutable subscribe_params : Yojson.Safe.t list list;
  mutable unsubscribes : string list;
  mutable errors : exn list;
}

let new_server () =
  {
    connections = 0;
    current = None;
    subscribes = [];
    subscribe_params = [];
    unsubscribes = [];
    errors = [];
  }

let record server exn =
  match exn with
  | Eio.Cancel.Cancelled _ -> ()
  | _ -> server.errors <- exn :: server.errors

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
  (request_line, headers [])

let header name headers = List.assoc_opt name headers

let write_response flow status_line headers =
  let text =
    status_line ^ "\r\n"
    ^ String.concat ""
        (List.map (fun (name, value) -> name ^ ": " ^ value ^ "\r\n") headers)
    ^ "\r\n"
  in
  Eio.Flow.copy_string text flow

let accept_handshake flow reader =
  let request_line, headers = read_handshake reader in
  let key =
    match header "sec-websocket-key" headers with
    | Some key -> key
    | None -> failf "the handshake has no Sec-WebSocket-Key"
  in
  write_response flow "HTTP/1.1 101 Switching Protocols"
    [
      ("Upgrade", "websocket");
      ("Connection", "Upgrade");
      ("Sec-WebSocket-Accept", base64_sha1 (key ^ accept_guid));
    ];
  request_line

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

type frame = { opcode : int; payload : string }

let read_frame reader =
  let header = read_exact reader 2 in
  let first = Char.code header.[0] and second = Char.code header.[1] in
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
  { opcode; payload }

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

let subscription_response id subscription_id =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", `Int id);
      ("result", `String subscription_id);
    ]
  |> Yojson.Safe.to_string

let unsubscribe_response id =
  `Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("result", `Bool true) ]
  |> Yojson.Safe.to_string

let notification ~subscription result =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("method", `String "eth_subscription");
      ( "params",
        `Assoc [ ("subscription", `String subscription); ("result", result) ] );
    ]
  |> Yojson.Safe.to_string

let header_notification ~subscription block =
  notification ~subscription (Block.to_json (as_block block))

let log_notification ~subscription log =
  notification ~subscription (Log.to_json log)

let handle_connection server flow =
  let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
  ignore (accept_handshake flow reader);
  let frame = read_frame reader in
  if frame.opcode <> 0x1 then failf "the client did not send a subscribe frame";
  let method_ = request_method frame.payload in
  let params = request_params frame.payload in
  let subscription_id =
    "0x" ^ string_of_int (List.length server.subscribes + 1)
  in
  server.subscribes <- server.subscribes @ [ method_ ];
  server.subscribe_params <- server.subscribe_params @ [ params ];
  let id = match request_id frame.payload with `Int id -> id | _ -> 1 in
  write_frame flow ~fin:true ~opcode:0x1
    (subscription_response id subscription_id);
  let outbound = Eio.Stream.create 16 in
  server.connections <- server.connections + 1;
  server.current <- Some { outbound; subscription_id };
  Eio.Switch.run @@ fun connection_sw ->
  Eio.Fiber.fork ~sw:connection_sw (fun () ->
      let rec read () =
        try
          let frame = read_frame reader in
          match frame.opcode with
          | 0x1 -> (
              match Yojson.Safe.from_string frame.payload with
              | `Assoc fields -> (
                  match List.assoc_opt "method" fields with
                  | Some (`String "eth_unsubscribe") -> (
                      match List.assoc_opt "params" fields with
                      | Some (`List [ `String id ]) ->
                          server.unsubscribes <- server.unsubscribes @ [ id ];
                          Eio.Stream.add outbound
                            (Text (unsubscribe_response 2))
                      | _ -> ())
                  | _ -> ())
              | _ -> ())
          | _ ->
              ();
              read ()
        with _ -> ()
      in
      read ());
  let rec write () =
    match Eio.Stream.take outbound with
    | Text text ->
        write_frame flow ~fin:true ~opcode:0x1 text;
        write ()
    | Kill -> Eio.Flow.shutdown flow `All
  in
  try write () with _ -> ()

let with_server env action =
  Eio.Switch.run @@ fun sw ->
  let listener =
    Eio.Net.listen ~sw ~backlog:8 env#net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | _ -> Alcotest.fail "the test listener is not TCP"
  in
  let server = new_server () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server
        ~on_error:(fun exn -> record server exn)
        listener
        (fun flow _address ->
          try handle_connection server flow with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> record server exn));
  let result =
    action ~sw server ("ws://127.0.0.1:" ^ string_of_int port ^ "/")
  in
  Eio.Fiber.yield ();
  match server.errors with [] -> result | exn :: _ -> raise exn

let backoff =
  { Wei_eio.Watch.initial_delay_s = 0.01; max_delay_s = 0.05; jitter_s = 0.0 }

let make_websocket env uri =
  Wei_eio.Watch.websocket ~net:env#net ~clock:env#clock ~backoff
    (Uri.of_string uri)

let wait_until clock predicate =
  let rec loop remaining =
    if predicate () then true
    else if remaining <= 0 then false
    else (
      Eio.Time.sleep clock 0.01;
      loop (remaining - 1))
  in
  loop 300

let current_subscription server =
  match server.current with
  | Some connection -> connection.subscription_id
  | None -> Alcotest.fail "the fake server has no connection"

let send server text =
  match server.current with
  | Some connection -> Eio.Stream.add connection.outbound (Text text)
  | None -> Alcotest.fail "the fake server has no connection"

let kill server =
  match server.current with
  | Some connection -> Eio.Stream.add connection.outbound Kill
  | None -> Alcotest.fail "the fake server has no connection"

let with_provider chain action =
  match Wei_eio.Provider.create (transport chain) with
  | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
  | Ok provider -> action provider

let added_logs seen : Log.t list =
  List.filter_map
    (function Log.Added log -> Some log | Log.Removed _ -> None)
    (List.rev !seen)

let removed_logs seen : Log.t list =
  List.filter_map
    (function Log.Removed log -> Some log | Log.Added _ -> None)
    (List.rev !seen)

let log_equal (left : Log.t) (right : Log.t) = Log.equal left right

let test_logs_subscription_wakes_polling env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let chain = ref [ block0 ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
          (try
             Eio.Switch.run @@ fun watcher_sw ->
             Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
               ~poll_interval_s:5.0 ~websocket:(make_websocket env uri) provider
               filter (fun change -> seen := change :: !seen);
             if not (wait_until env#clock (fun () -> server.connections >= 1))
             then Alcotest.fail "the subscription did not connect";
             Alcotest.(check string)
               "subscribe method" "eth_subscribe"
               (List.hd server.subscribes);
             let block1 =
               {
                 number = Z.one;
                 hash = hash_of_int 1;
                 parent = block0.hash;
                 logs =
                   [
                     make_log
                       ~block:(make_block ~number:1 ~parent:block0.hash ())
                       0;
                   ];
               }
             in
             chain := !chain @ [ block1 ];
             let log = List.hd block1.logs in
             send server
               (log_notification
                  ~subscription:(current_subscription server)
                  log);
             if not (wait_until env#clock (fun () -> !seen <> [])) then
               Alcotest.fail "the notification did not wake the poller";
             Eio.Switch.fail watcher_sw Exit
           with Exit -> ());
          match added_logs seen with
          | [ log ] ->
              Alcotest.(check string)
                "log hash"
                (Hash.to_hex (hash_of_int 1))
                (Hash.to_hex log.Log.block_hash)
          | logs ->
              Alcotest.failf "expected one Added event, got %d"
                (List.length logs)))

let test_fault_no_logs_lost env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let chain = ref [ block0 ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          let expected = ref [] in
          let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
          (try
             Eio.Switch.run @@ fun watcher_sw ->
             Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
               ~poll_interval_s:5.0 ~websocket:(make_websocket env uri) provider
               filter (fun change -> seen := change :: !seen);
             if not (wait_until env#clock (fun () -> server.connections >= 1))
             then Alcotest.fail "the subscription did not connect";
             kill server;
             for number = 1 to 3 do
               let previous = List.hd (List.rev !chain) in
               let block =
                 {
                   number = Z.of_int number;
                   hash = hash_of_int number;
                   parent = previous.hash;
                   logs =
                     [
                       make_log
                         ~block:
                           {
                             number = Z.of_int number;
                             hash = hash_of_int number;
                             parent = previous.hash;
                             logs = [];
                           }
                         0;
                     ];
                 }
               in
               expected := List.hd block.logs :: !expected;
               chain := !chain @ [ block ]
             done;
             if not (wait_until env#clock (fun () -> server.connections >= 2))
             then Alcotest.fail "the subscription did not reconnect";
             if
               not
                 (wait_until env#clock (fun () ->
                      List.length (added_logs seen) >= 3))
             then Alcotest.fail "logs were lost across the reconnect";
             Eio.Switch.fail watcher_sw Exit
           with Exit -> ());
          let actual = added_logs seen in
          Alcotest.(check int) "one Added per log" 3 (List.length actual);
          List.iter
            (fun expected ->
              if not (List.exists (log_equal expected) actual) then
                Alcotest.failf "missing log %s"
                  (Hash.to_hex expected.Log.block_hash))
            (List.rev !expected)))

let test_reconnect_overlap_deduplicated env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let log0 = make_log ~block:block0 0 in
  let chain = ref [ { block0 with logs = [ log0 ] } ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
          try
            Eio.Switch.run @@ fun watcher_sw ->
            Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
              ~poll_interval_s:5.0 ~websocket:(make_websocket env uri) provider
              filter (fun change -> seen := change :: !seen);
            if not (wait_until env#clock (fun () -> server.connections >= 1))
            then Alcotest.fail "the subscription did not connect";
            if not (wait_until env#clock (fun () -> added_logs seen <> [])) then
              Alcotest.fail "the initial log was not delivered";
            kill server;
            if not (wait_until env#clock (fun () -> server.connections >= 2))
            then Alcotest.fail "the subscription did not reconnect";
            Eio.Time.sleep env#clock 0.3;
            Alcotest.(check int)
              "the overlap was deduplicated" 1
              (List.length (added_logs seen));
            Eio.Switch.fail watcher_sw Exit
          with Exit -> ()))

let test_reorg_during_outage env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let block1 = make_block ~number:1 ~parent:(hash_of_int 0) () in
  let log_a = make_log ~block:block1 0 in
  let chain = ref [ block0; { block1 with logs = [ log_a ] } ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
          (try
             Eio.Switch.run @@ fun watcher_sw ->
             Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
               ~poll_interval_s:5.0 ~websocket:(make_websocket env uri) provider
               filter (fun change -> seen := change :: !seen);
             if not (wait_until env#clock (fun () -> server.connections >= 1))
             then Alcotest.fail "the subscription did not connect";
             if not (wait_until env#clock (fun () -> added_logs seen <> []))
             then Alcotest.fail "the initial log was not delivered";
             kill server;
             let replacement =
               {
                 number = Z.one;
                 hash = hash_of_int 11;
                 parent = block0.hash;
                 logs = [];
               }
             in
             let log_b = make_log ~block:replacement 0 in
             chain := [ block0; { replacement with logs = [ log_b ] } ];
             if not (wait_until env#clock (fun () -> server.connections >= 2))
             then Alcotest.fail "the subscription did not reconnect";
             if
               not
                 (wait_until env#clock (fun () ->
                      List.length (removed_logs seen) >= 1
                      && List.length (added_logs seen) >= 2))
             then Alcotest.fail "the reorg during the outage was not reported";
             Eio.Switch.fail watcher_sw Exit
           with Exit -> ());
          let removed = removed_logs seen in
          let added = added_logs seen in
          Alcotest.(check int) "one Removed" 1 (List.length removed);
          Alcotest.(check string)
            "removed the orphan"
            (Hash.to_hex log_a.block_hash)
            (Hash.to_hex (List.hd removed).Log.block_hash);
          Alcotest.(check int)
            "the replacement and the first log" 2 (List.length added);
          Alcotest.(check bool)
            "replacement Added" true
            (List.exists
               (fun (log : Log.t) ->
                 Hash.equal log.Log.block_hash (hash_of_int 11))
               added)))

let test_subscription_failure_keeps_polling env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let log0 = make_log ~block:block0 0 in
  let chain = ref [ { block0 with logs = [ log0 ] } ] in
  with_provider chain (fun provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:Block.Earliest () in
      (try
         Eio.Switch.run @@ fun watcher_sw ->
         let websocket =
           Wei_eio.Watch.websocket ~net:env#net ~clock:env#clock ~backoff
             (Uri.of_string "ws://127.0.0.1:1/")
         in
         Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
           ~poll_interval_s:0.02 ~websocket provider filter (fun change ->
             seen := change :: !seen);
         if not (wait_until env#clock (fun () -> added_logs seen <> [])) then
           Alcotest.fail "polling stopped when the subscription failed";
         Eio.Switch.fail watcher_sw Exit
       with Exit -> ());
      Alcotest.(check int)
        "the poll saw the log" 1
        (List.length (added_logs seen)))

let test_blocks_subscription env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let chain = ref [ block0 ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          (try
             Eio.Switch.run @@ fun watcher_sw ->
             Wei_eio.Watch.blocks ~sw:watcher_sw ~clock:env#clock
               ~poll_interval_s:5.0 ~from:Z.one
               ~websocket:(make_websocket env uri) provider (fun header ->
                 seen := header :: !seen);
             if not (wait_until env#clock (fun () -> server.connections >= 1))
             then Alcotest.fail "the subscription did not connect";
             Alcotest.(check string)
               "subscribe method" "eth_subscribe"
               (List.hd server.subscribes);
             let block1 = make_block ~number:1 ~parent:(hash_of_int 0) () in
             chain := !chain @ [ block1 ];
             send server
               (header_notification
                  ~subscription:(current_subscription server)
                  block1);
             if
               not
                 (wait_until env#clock (fun () ->
                      List.exists
                        (fun header -> Z.equal header.Block.number Z.one)
                        !seen))
             then
               Alcotest.fail "the newHeads notification did not wake the poller";
             Eio.Switch.fail watcher_sw Exit
           with Exit -> ());
          Alcotest.(check bool)
            "block one" true
            (List.exists
               (fun header -> Z.equal header.Block.number Z.one)
               !seen)))

let test_unsubscribe_on_stop env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let chain = ref [ block0 ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
          (try
             Eio.Switch.run @@ fun watcher_sw ->
             Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
               ~poll_interval_s:5.0 ~websocket:(make_websocket env uri) provider
               filter (fun change -> seen := change :: !seen);
             if not (wait_until env#clock (fun () -> server.connections >= 1))
             then Alcotest.fail "the subscription did not connect";
             let block1 =
               {
                 number = Z.one;
                 hash = hash_of_int 1;
                 parent = block0.hash;
                 logs = [];
               }
             in
             let log = make_log ~block:block1 0 in
             chain := [ block0; { block1 with logs = [ log ] } ];
             send server
               (log_notification
                  ~subscription:(current_subscription server)
                  log);
             if not (wait_until env#clock (fun () -> added_logs seen <> []))
             then Alcotest.fail "the subscription did not deliver a log";
             Eio.Switch.fail watcher_sw Exit
           with Exit -> ());
          if not (wait_until env#clock (fun () -> server.unsubscribes <> []))
          then Alcotest.fail "the watcher did not send eth_unsubscribe";
          Alcotest.(check string)
            "unsubscribe id"
            (match server.current with
            | Some connection -> connection.subscription_id
            | None -> "")
            (List.hd server.unsubscribes)))

let test_backoff_grows_across_immediate_closes env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let chain = ref [ block0 ] in
  let connect_times = ref [] in
  let close_after_healthy = Eio.Stream.create 1 in
  let dropped_healthy_at = ref 0.0 in
  Eio.Switch.run @@ fun sw ->
  let listener =
    Eio.Net.listen ~sw ~backlog:8 env#net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | _ -> Alcotest.fail "the test listener is not TCP"
  in
  let count = ref 0 in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server
        ~on_error:(fun _ -> ())
        listener
        (fun flow _addr ->
          try
            let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
            ignore (accept_handshake flow reader);
            let frame = read_frame reader in
            let id =
              match request_id frame.payload with `Int id -> id | _ -> 1
            in
            incr count;
            let n = !count in
            write_frame flow ~fin:true ~opcode:0x1
              (subscription_response id ("0x" ^ string_of_int n));
            connect_times := Eio.Time.now env#clock :: !connect_times;
            if n <= 3 then Eio.Flow.shutdown flow `All
            else if n = 4 then (
              Eio.Stream.take close_after_healthy;
              dropped_healthy_at := Eio.Time.now env#clock;
              Eio.Flow.shutdown flow `All)
            else Eio.Stream.take (Eio.Stream.create 0)
          with _ -> ()));
  let uri = Uri.of_string ("ws://127.0.0.1:" ^ string_of_int port ^ "/") in
  let test_backoff =
    { Wei_eio.Watch.initial_delay_s = 0.04; max_delay_s = 0.18; jitter_s = 0.0 }
  in
  let websocket =
    Wei_eio.Watch.websocket ~net:env#net ~clock:env#clock ~backoff:test_backoff
      uri
  in
  with_provider chain (fun provider ->
      (try
         Eio.Switch.run @@ fun watcher_sw ->
         Wei_eio.Watch.blocks ~sw:watcher_sw ~clock:env#clock
           ~poll_interval_s:5.0 ~from:Z.one ~websocket provider (fun _ -> ());
         if
           not
             (wait_until env#clock (fun () -> List.length !connect_times >= 4))
         then Alcotest.fail "did not reach fourth connection";
         (* Stay healthy longer than max_delay_s (0.18 s), then close once. *)
         Eio.Time.sleep env#clock 0.22;
         Eio.Stream.add close_after_healthy ();
         if
           not
             (wait_until env#clock (fun () -> List.length !connect_times >= 5))
         then Alcotest.fail "did not reconnect after healthy session";
         Eio.Switch.fail watcher_sw Exit
       with Exit -> ());
      match List.rev !connect_times with
      | t1 :: t2 :: t3 :: t4 :: t5 :: _ ->
          let d1 = t2 -. t1 in
          let d2 = t3 -. t2 in
          let d3 = t4 -. t3 in
          let d_reset = t5 -. !dropped_healthy_at in
          Alcotest.(check bool)
            "second backoff exceeds first" true
            (d1 >= 0.03 && d2 >= 0.065 && d2 > d1 +. 0.02);
          Alcotest.(check bool)
            "third backoff exceeds second" true
            (d3 >= 0.13 && d3 > d2 +. 0.04);
          Alcotest.(check bool)
            "healthy session resets backoff to initial delay" true
            (d_reset < 0.10)
      | _ -> Alcotest.fail "expected at least five connection timestamps")

let test_burst_and_finite_to_block_closes_ws env =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let block1 = make_block ~number:1 ~parent:block0.hash () in
  let block1 =
    {
      block1 with
      logs = [ make_log ~block:block1 0; make_log ~block:block1 1 ];
    }
  in
  let chain = ref [ block0 ] in
  with_server env (fun ~sw:_ server uri ->
      with_provider chain (fun provider ->
          let seen = ref [] in
          let websocket = make_websocket env uri in
          let filter =
            Log.filter ~from_block:(Block.Number Z.zero)
              ~to_block:(Block.Number Z.one) ()
          in
          (* The switch must terminate on its own once to_block is reached,
             closing the WebSocket subscription without leaking a fiber. *)
          let finished =
            Eio.Time.with_timeout env#clock 2.0 (fun () ->
                Eio.Switch.run @@ fun watcher_sw ->
                Wei_eio.Watch.logs ~sw:watcher_sw ~clock:env#clock
                  ~poll_interval_s:5.0 ~websocket provider filter (fun change ->
                    seen := change :: !seen);
                if
                  not (wait_until env#clock (fun () -> server.connections >= 1))
                then Alcotest.fail "the subscription did not connect";
                chain := [ block0; block1 ];
                let subscription = current_subscription server in
                for _ = 1 to 10 do
                  List.iter
                    (fun log ->
                      send server (log_notification ~subscription log))
                    block1.logs
                done;
                Ok ())
          in
          (match finished with
          | Ok () -> ()
          | Error `Timeout ->
              Alcotest.fail
                "finite to_block watcher hung with leaked WebSocket fiber");
          Alcotest.(check int)
            "delivered both logs in bounded range" 2 (List.length !seen)))

let test_websocket_timeout_validation_and_subscribe_timeout env =
  List.iter
    (fun timeout_s ->
      match
        Wei_eio.Watch.websocket ~net:env#net ~clock:env#clock ~timeout_s
          (Uri.of_string "ws://127.0.0.1:1/")
      with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail "invalid Watch.websocket timeout_s was accepted")
    [ Float.nan; Float.infinity; Float.neg_infinity; 0.0; -1.0 ];
  let attempts = ref 0 in
  let subscribed = ref false in
  Eio.Switch.run @@ fun server_sw ->
  let listener =
    Eio.Net.listen ~sw:server_sw ~backlog:8 env#net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | _ -> Alcotest.fail "the test listener is not TCP"
  in
  Eio.Fiber.fork_daemon ~sw:server_sw (fun () ->
      Eio.Net.run_server
        ~on_error:(fun _ -> ())
        listener
        (fun flow _address ->
          incr attempts;
          let attempt = !attempts in
          let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
          ignore (accept_handshake flow reader);
          let frame = read_frame reader in
          if attempt = 1 then
            (* Stall before replying to eth_subscribe; timeout_s must cut it. *)
            Eio.Time.sleep env#clock 2.0
          else
            let id =
              match request_id frame.payload with `Int id -> id | _ -> 1
            in
            write_frame flow ~fin:true ~opcode:0x1
              (subscription_response id "0x2");
            subscribed := true;
            Eio.Time.sleep env#clock 2.0));
  let uri = "ws://127.0.0.1:" ^ string_of_int port ^ "/" in
  let websocket =
    Wei_eio.Watch.websocket ~net:env#net ~clock:env#clock ~timeout_s:0.05
      ~backoff (Uri.of_string uri)
  in
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let chain = ref [ block0 ] in
  with_provider chain (fun provider ->
      try
        Eio.Switch.run @@ fun watcher_sw ->
        Wei_eio.Watch.blocks ~sw:watcher_sw ~clock:env#clock
          ~poll_interval_s:5.0 ~websocket provider (fun _ -> ());
        Alcotest.(check bool)
          "stalled eth_subscribe timed out and reconnected" true
          (wait_until env#clock (fun () -> !subscribed));
        Eio.Switch.fail watcher_sw Exit
      with Exit -> ())

let () =
  Eio_main.run @@ fun env ->
  Alcotest.run "wei_eio_subscriptions"
    [
      ( "subscriptions",
        [
          Alcotest.test_case "logs subscription wakes polling" `Quick (fun () ->
              test_logs_subscription_wakes_polling env);
          Alcotest.test_case "fault loses no logs" `Quick (fun () ->
              test_fault_no_logs_lost env);
          Alcotest.test_case "reconnect overlap deduplicated" `Quick (fun () ->
              test_reconnect_overlap_deduplicated env);
          Alcotest.test_case "reorg during outage" `Quick (fun () ->
              test_reorg_during_outage env);
          Alcotest.test_case "subscription failure keeps polling" `Quick
            (fun () -> test_subscription_failure_keeps_polling env);
          Alcotest.test_case "blocks subscription" `Quick (fun () ->
              test_blocks_subscription env);
          Alcotest.test_case "unsubscribe on stop" `Quick (fun () ->
              test_unsubscribe_on_stop env);
          Alcotest.test_case "backoff grows across immediate closes" `Quick
            (fun () -> test_backoff_grows_across_immediate_closes env);
          Alcotest.test_case "burst wakeup and finite to_block closes ws" `Quick
            (fun () -> test_burst_and_finite_to_block_closes_ws env);
          Alcotest.test_case "timeout_s validation and subscribe timeout" `Quick
            (fun () ->
              test_websocket_timeout_validation_and_subscribe_timeout env);
        ] );
    ]
