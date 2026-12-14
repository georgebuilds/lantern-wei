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

let wait_for env count seen =
  let rec loop () =
    if List.length !seen >= count then ()
    else (
      Eio.Time.sleep env#clock 0.01;
      loop ())
  in
  loop ()

let run_until env ~events ~seen ~action =
  try
    Eio.Switch.run @@ fun sw ->
    action sw;
    wait_for env events seen;
    Eio.Switch.fail sw Exit
  with Exit -> ()

let with_transport transport action =
  Eio_mock.Backend.run_full (fun env ->
      match Wei_eio.Provider.create transport with
      | Error error -> Alcotest.failf "unexpected error: %a" Wei.Error.pp error
      | Ok provider -> action env provider)

let with_provider chain = with_transport (transport chain)
let numbers headers = List.map (fun header -> header.Block.number) headers

let test_blocks () =
  let chain = ref [ make_block ~number:0 ~parent:zero_hash () ] in
  chain := !chain @ [ make_block ~number:1 ~parent:(hash_of_int 0) () ];
  chain := !chain @ [ make_block ~number:2 ~parent:(hash_of_int 1) () ];
  with_provider chain (fun env provider ->
      let seen = ref [] in
      run_until env ~events:2 ~seen ~action:(fun sw ->
          Wei_eio.Watch.blocks ~sw ~clock:env#clock ~poll_interval_s:0.01
            ~from:(Z.of_int 1) provider (fun header -> seen := header :: !seen));
      Alcotest.(check (list string))
        "blocks" [ "1"; "2" ]
        (List.map Z.to_string (numbers (List.rev !seen))))

let test_blocks_reorg () =
  let chain = ref [ make_block ~number:0 ~parent:zero_hash () ] in
  chain := !chain @ [ make_block ~number:1 ~parent:(hash_of_int 0) () ];
  with_provider chain (fun env provider ->
      let seen = ref [] in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.blocks ~sw ~clock:env#clock ~poll_interval_s:0.01
           ~from:Z.zero provider (fun header -> seen := header :: !seen);
         wait_for env 2 seen;
         let new_one =
           { (List.nth !chain 1) with hash = hash_of_int 11; logs = [] }
         in
         let new_two =
           {
             number = Z.of_int 2;
             hash = hash_of_int 12;
             parent = new_one.hash;
             logs = [];
           }
         in
         chain := [ List.hd !chain; new_one; new_two ];
         wait_for env 4 seen;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      let expected_one = List.nth !chain 1 in
      let expected_two = List.nth !chain 2 in
      let last_two =
        List.filteri (fun index _ -> index >= 2) (List.rev !seen)
      in
      Alcotest.(check (list string))
        "replacement blocks"
        [ Z.to_string expected_one.number; Z.to_string expected_two.number ]
        (List.map Z.to_string (numbers last_two));
      Alcotest.(check string)
        "new hash"
        (Hash.to_hex expected_two.hash)
        (Hash.to_hex (List.nth last_two 1).Block.hash))

let test_logs_reorg () =
  let first = make_block ~number:0 ~parent:zero_hash () in
  let log_a = make_log ~block:first 0 in
  let chain = ref [ { first with logs = [ log_a ] } ] in
  with_provider chain (fun env provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.01 provider
           filter (fun change -> seen := change :: !seen);
         wait_for env 1 seen;
         let replacement =
           {
             number = Z.zero;
             hash = hash_of_int 21;
             parent = zero_hash;
             logs = [];
           }
         in
         let log_b = make_log ~block:replacement 0 in
         chain := [ { replacement with logs = [ log_b ] } ];
         wait_for env 3 seen;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      Alcotest.(check int) "three changes" 3 (List.length !seen);
      let log_b = List.hd (List.hd !chain).logs in
      match List.rev !seen with
      | [ Log.Added a; Log.Removed removed; Log.Added b ] ->
          Alcotest.(check string)
            "first"
            (Hash.to_hex log_a.block_hash)
            (Hash.to_hex a.Log.block_hash);
          Alcotest.(check string)
            "removed"
            (Hash.to_hex log_a.block_hash)
            (Hash.to_hex removed.Log.block_hash);
          Alcotest.(check string)
            "second"
            (Hash.to_hex log_b.block_hash)
            (Hash.to_hex b.Log.block_hash)
      | _ -> Alcotest.fail "expected Added, Removed, Added")

let test_logs_retry_delay () =
  let first = make_block ~number:0 ~parent:zero_hash () in
  let log = make_log ~block:first 0 in
  let chain = ref [ { first with logs = [ log ] } ] in
  let calls = ref 0 in
  let transport =
    transport
      ~head:(fun () -> Z.one)
      ~on_block_request:(fun () ->
        incr calls;
        Eio.Fiber.yield ())
      chain
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
      try
        Eio.Switch.run @@ fun sw ->
        Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.05 provider
          filter (fun change -> seen := change :: !seen);
        wait_for env 1 seen;
        let before = !calls in
        Eio.Time.sleep env#clock 0.2;
        let after = !calls in
        Alcotest.(check bool)
          "failed block fetches are retried after the poll interval" true
          (after - before < 20);
        Eio.Switch.fail sw Exit
      with Exit -> ())

let test_logs_retry_finalized_stop () =
  let first = make_block ~number:0 ~parent:zero_hash () in
  let second = make_block ~number:1 ~parent:first.hash () in
  let chain =
    ref
      [
        { first with logs = [ make_log ~block:first 0 ] };
        { second with logs = [ make_log ~block:second 0 ] };
      ]
  in
  let upstream = transport chain in
  let finality_requests = ref 0 in
  let transport =
    Wei_eio.Transport.of_fun ~name:"finality" (fun body ->
        match (request_method body, request_params body) with
        | "eth_getBlockByNumber", `String "finalized" :: _ ->
            incr finality_requests;
            let block =
              if !finality_requests = 1 then `Null
              else Block.to_json (as_block first)
            in
            Ok (result body block)
        | _ ->
            Wei_eio.Transport.send upstream body
            |> Result.map_error (fun error -> error.Wei.Error.reason))
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      let filter =
        Log.filter ~from_block:Block.Earliest ~to_block:Block.Finalized ()
      in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.01 provider
           filter (fun change -> seen := change :: !seen);
         Eio.Time.sleep env#clock 0.1;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      Alcotest.(check int) "finalized lookups" 2 !finality_requests;
      match !seen with
      | [ Log.Added log ] ->
          Alcotest.(check string)
            "only the finalized block" "0"
            (Z.to_string log.block_number)
      | _ -> Alcotest.fail "expected one finalized log")

let test_blocks_retry_initial_head () =
  let chain =
    ref
      [
        make_block ~number:0 ~parent:zero_hash ();
        make_block ~number:1 ~parent:(hash_of_int 0) ();
        make_block ~number:2 ~parent:(hash_of_int 1) ();
      ]
  in
  let upstream = transport chain in
  let head_calls = ref 0 in
  let transport =
    Wei_eio.Transport.of_fun ~name:"initial-head" (fun body ->
        match request_method body with
        | "eth_blockNumber" ->
            incr head_calls;
            if !head_calls = 1 then Error Wei.Error.Timeout
            else
              Wei_eio.Transport.send upstream body
              |> Result.map_error (fun error -> error.Wei.Error.reason)
        | _ ->
            Wei_eio.Transport.send upstream body
            |> Result.map_error (fun error -> error.Wei.Error.reason))
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.blocks ~sw ~clock:env#clock ~poll_interval_s:0.01
           provider (fun header -> seen := header :: !seen);
         Eio.Time.sleep env#clock 0.05;
         Alcotest.(check int) "no history replay" 0 (List.length !seen);
         chain := !chain @ [ make_block ~number:3 ~parent:(hash_of_int 2) () ];
         wait_for env 1 seen;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      Alcotest.(check (list string))
        "only new block after recovered head" [ "3" ]
        (List.map Z.to_string (numbers (List.rev !seen))))

let test_logs_retry_initial_head () =
  let first = make_block ~number:0 ~parent:zero_hash () in
  let second = make_block ~number:1 ~parent:first.hash () in
  let chain =
    ref
      [
        { first with logs = [ make_log ~block:first 0 ] };
        { second with logs = [ make_log ~block:second 0 ] };
      ]
  in
  let upstream = transport chain in
  let head_calls = ref 0 in
  let transport =
    Wei_eio.Transport.of_fun ~name:"logs-initial-head" (fun body ->
        match request_method body with
        | "eth_blockNumber" ->
            incr head_calls;
            if !head_calls = 1 then Error Wei.Error.Timeout
            else
              Wei_eio.Transport.send upstream body
              |> Result.map_error (fun error -> error.Wei.Error.reason)
        | _ ->
            Wei_eio.Transport.send upstream body
            |> Result.map_error (fun error -> error.Wei.Error.reason))
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:Block.Latest () in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.01 provider
           filter (fun change -> seen := change :: !seen);
         wait_for env 1 seen;
         Eio.Time.sleep env#clock 0.03;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      match List.rev !seen with
      | [ Log.Added log ] ->
          Alcotest.(check string)
            "starts at current head without replaying block 0" "1"
            (Z.to_string log.block_number)
      | _ -> Alcotest.fail "expected only the head block log")

let test_logs_retry_finalized_start () =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let block1 = make_block ~number:1 ~parent:block0.hash () in
  let block2 = make_block ~number:2 ~parent:block1.hash () in
  let chain =
    ref
      [
        { block0 with logs = [ make_log ~block:block0 0 ] };
        { block1 with logs = [ make_log ~block:block1 0 ] };
        { block2 with logs = [ make_log ~block:block2 0 ] };
      ]
  in
  let upstream = transport chain in
  let finality_requests = ref 0 in
  let transport =
    Wei_eio.Transport.of_fun ~name:"finality-start" (fun body ->
        match (request_method body, request_params body) with
        | "eth_getBlockByNumber", `String "finalized" :: _ ->
            incr finality_requests;
            let block =
              if !finality_requests = 1 then `Null
              else Block.to_json (as_block block1)
            in
            Ok (result body block)
        | _ ->
            Wei_eio.Transport.send upstream body
            |> Result.map_error (fun error -> error.Wei.Error.reason))
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:Block.Finalized () in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.01 provider
           filter (fun change -> seen := change :: !seen);
         wait_for env 2 seen;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      Alcotest.(check bool)
        "retried finalized start lookup" true (!finality_requests >= 2);
      let block_numbers =
        List.filter_map
          (function
            | Log.Added log -> Some (Z.to_string log.block_number)
            | Log.Removed _ -> None)
          (List.rev !seen)
      in
      Alcotest.(check (list string))
        "neither replays block 0 nor skips block 1" [ "1"; "2" ] block_numbers)

let test_logs_mid_poll_reorg () =
  let block0 = make_block ~number:0 ~parent:zero_hash () in
  let block1_old =
    { number = Z.one; hash = hash_of_int 110; parent = block0.hash; logs = [] }
  in
  let block1_old =
    { block1_old with logs = [ make_log ~block:block1_old 0 ] }
  in
  let block1_new =
    { number = Z.one; hash = hash_of_int 120; parent = block0.hash; logs = [] }
  in
  let block1_new =
    { block1_new with logs = [ make_log ~block:block1_new 0 ] }
  in
  let chain = ref [ block0; block1_old ] in
  let upstream = transport chain in
  let reorged = ref false in
  let transport =
    Wei_eio.Transport.of_fun ~name:"mid-poll-reorg" (fun body ->
        let reply =
          Wei_eio.Transport.send upstream body
          |> Result.map_error (fun error -> error.Wei.Error.reason)
        in
        if (not !reorged) && request_method body = "eth_getLogs" then (
          reorged := true;
          chain := [ block0; block1_new ]);
        reply)
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:(Block.Number Z.zero) () in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.01 provider
           filter (fun change -> seen := change :: !seen);
         wait_for env 1 seen;
         Eio.Time.sleep env#clock 0.05;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      match List.rev !seen with
      | [ Log.Added log ] ->
          Alcotest.(check string)
            "emits only canonical replacement block log"
            (Hash.to_hex block1_new.hash)
            (Hash.to_hex log.block_hash)
      | changes ->
          Alcotest.failf "expected exactly one canonical log, got %d"
            (List.length changes))

let test_logs_initial_block_mid_poll_reorg () =
  let b0 = make_block ~number:0 ~parent:zero_hash () in
  let b1 = make_block ~number:1 ~parent:b0.hash () in
  let b2 = make_block ~number:2 ~parent:b1.hash () in
  let b3 = make_block ~number:3 ~parent:b2.hash () in
  let b4 = make_block ~number:4 ~parent:b3.hash () in
  let with_log block = { block with logs = [ make_log ~block 0 ] } in
  let prefix = List.map with_log [ b0; b1; b2; b3; b4 ] in
  let b5_old =
    { number = Z.of_int 5; hash = hash_of_int 510; parent = b4.hash; logs = [] }
    |> with_log
  in
  let b5_new =
    { number = Z.of_int 5; hash = hash_of_int 520; parent = b4.hash; logs = [] }
    |> with_log
  in
  let chain = ref (prefix @ [ b5_old ]) in
  let upstream = transport chain in
  let reorged = ref false in
  let by_hash_calls = ref 0 in
  let transport =
    Wei_eio.Transport.of_fun ~name:"initial-block-reorg" (fun body ->
        let method_ = request_method body in
        if method_ = "eth_getBlockByHash" then incr by_hash_calls;
        let reply =
          Wei_eio.Transport.send upstream body
          |> Result.map_error (fun error -> error.Wei.Error.reason)
        in
        if (not !reorged) && method_ = "eth_getLogs" then (
          reorged := true;
          chain := prefix @ [ b5_new ]);
        reply)
  in
  with_transport transport (fun env provider ->
      let seen = ref [] in
      let filter = Log.filter ~from_block:(Block.Number (Z.of_int 5)) () in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.logs ~sw ~clock:env#clock ~poll_interval_s:0.01
           ~reorg_depth:2 provider filter (fun change ->
             seen := change :: !seen);
         wait_for env 1 seen;
         Eio.Time.sleep env#clock 0.05;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      Alcotest.(check int) "no ancestor walk on empty history" 0 !by_hash_calls;
      match List.rev !seen with
      | [ Log.Added log ] ->
          Alcotest.(check string)
            "does not emit logs before from_block" "5"
            (Z.to_string log.block_number);
          Alcotest.(check string)
            "emits replacement block log" (Hash.to_hex b5_new.hash)
            (Hash.to_hex log.block_hash)
      | changes ->
          Alcotest.failf "expected one canonical log at block 5, got %d"
            (List.length changes))

let test_blocks_deep_reorg_clamps_to_from () =
  let b0 = make_block ~number:0 ~parent:zero_hash () in
  let b1 = make_block ~number:1 ~parent:b0.hash () in
  let b2 = make_block ~number:2 ~parent:b1.hash () in
  let b3 = make_block ~number:3 ~parent:b2.hash () in
  let b4 = make_block ~number:4 ~parent:b3.hash () in
  let b5_a =
    { number = Z.of_int 5; hash = hash_of_int 501; parent = b4.hash; logs = [] }
  in
  let b5_b =
    { number = Z.of_int 5; hash = hash_of_int 502; parent = b4.hash; logs = [] }
  in
  let b6_b =
    {
      number = Z.of_int 6;
      hash = hash_of_int 602;
      parent = b5_b.hash;
      logs = [];
    }
  in
  let prefix = [ b0; b1; b2; b3; b4 ] in
  let chain = ref (prefix @ [ b5_a ]) in
  with_provider chain (fun env provider ->
      let seen = ref [] in
      (try
         Eio.Switch.run @@ fun sw ->
         Wei_eio.Watch.blocks ~sw ~clock:env#clock ~poll_interval_s:0.01
           ~reorg_depth:3 ~from:(Z.of_int 5) provider (fun header ->
             seen := header :: !seen);
         wait_for env 1 seen;
         chain := prefix @ [ b5_b; b6_b ];
         wait_for env 3 seen;
         Eio.Time.sleep env#clock 0.03;
         Eio.Switch.fail sw Exit
       with Exit -> ());
      let emitted = List.rev !seen in
      Alcotest.(check bool)
        "never rewinds before from block 5" true
        (List.for_all
           (fun (h : Block.header) -> Z.compare h.number (Z.of_int 5) >= 0)
           emitted);
      Alcotest.(check (list string))
        "emits 5a, then replacement 5b and 6b"
        [ Hash.to_hex b5_a.hash; Hash.to_hex b5_b.hash; Hash.to_hex b6_b.hash ]
        (List.map (fun (h : Block.header) -> Hash.to_hex h.hash) emitted))

let test_reorg_find_common_guards () =
  let b0 = make_block ~number:0 ~parent:zero_hash () in
  let b1_canonical =
    { number = Z.one; hash = hash_of_int 11; parent = b0.hash; logs = [] }
  in
  let b1_orphan =
    { number = Z.one; hash = hash_of_int 12; parent = b0.hash; logs = [] }
  in
  let wrong_height_block =
    { number = Z.of_int 99; hash = b1_orphan.hash; parent = b0.hash; logs = [] }
  in
  let chain = ref [ b0; b1_canonical ] in
  let upstream = transport chain in
  let transport =
    Wei_eio.Transport.of_fun ~name:"reorg-mismatch" (fun body ->
        match request_method body with
        | "eth_getBlockByHash" ->
            Ok (result body (Block.to_json (as_block wrong_height_block)))
        | _ ->
            Wei_eio.Transport.send upstream body
            |> Result.map_error (fun error -> error.Wei.Error.reason))
  in
  with_transport transport (fun _env provider ->
      Alcotest.check_raises "negative start_block"
        (Invalid_argument "Reorg.find_common: start_block must not be negative")
        (fun () ->
          ignore
            (Wei_eio.Reorg.find_common provider ~start_block:(-1L)
               ~cursor:(1L, b1_canonical.hash)));
      Alcotest.check_raises "negative cursor block"
        (Invalid_argument
           "Reorg.find_common: cursor block number must not be negative")
        (fun () ->
          ignore
            (Wei_eio.Reorg.find_common provider ~start_block:0L
               ~cursor:(-1L, b1_canonical.hash)));
      match
        Wei_eio.Reorg.find_common provider ~start_block:0L
          ~cursor:(1L, b1_orphan.hash)
      with
      | Error (Error.Decode { method_ = "eth_getBlockByHash"; _ }) -> ()
      | Ok _ ->
          Alcotest.fail
            "find_common accepted mismatched block number from \
             eth_getBlockByHash"
      | Error error -> Alcotest.failf "unexpected error: %a" Error.pp error)

let tests =
  [
    Alcotest.test_case "blocks" `Quick test_blocks;
    Alcotest.test_case "blocks reorg" `Quick test_blocks_reorg;
    Alcotest.test_case "logs reorg" `Quick test_logs_reorg;
    Alcotest.test_case "logs retry delay" `Quick test_logs_retry_delay;
    Alcotest.test_case "retry finalized stop" `Quick
      test_logs_retry_finalized_stop;
    Alcotest.test_case "blocks retry initial head" `Quick
      test_blocks_retry_initial_head;
    Alcotest.test_case "logs retry initial head" `Quick
      test_logs_retry_initial_head;
    Alcotest.test_case "logs retry finalized start" `Quick
      test_logs_retry_finalized_start;
    Alcotest.test_case "logs mid-poll reorg" `Quick test_logs_mid_poll_reorg;
    Alcotest.test_case "logs initial block mid-poll reorg" `Quick
      test_logs_initial_block_mid_poll_reorg;
    Alcotest.test_case "blocks deep reorg clamps to from" `Quick
      test_blocks_deep_reorg_clamps_to_from;
    Alcotest.test_case "reorg find_common guards" `Quick
      test_reorg_find_common_guards;
  ]

let () = Alcotest.run "wei_eio_watch" [ ("watch", tests) ]
