open Wei

let default_poll_interval_s = 1.0
let default_reorg_depth = 64
let default_max_blocks_per_poll = 100

type backoff = {
  initial_delay_s : float;
  max_delay_s : float;
  jitter_s : float;
}

let default_backoff =
  { initial_delay_s = 0.5; max_delay_s = 30.0; jitter_s = 0.25 }

type websocket = Ws_subscription.websocket

let websocket ~net ~clock ?(https : Transport.https option) ?headers ?timeout_s
    ?max_message_bytes ?(backoff = default_backoff) uri =
  Ws_subscription.websocket ~net ~clock ?https ?headers ?timeout_s
    ?max_message_bytes
    ~backoff:
      {
        Ws_subscription.initial_delay_s = backoff.initial_delay_s;
        max_delay_s = backoff.max_delay_s;
        jitter_s = backoff.jitter_s;
      }
    uri

type wakeup = { pending : bool Atomic.t; ready : Eio.Condition.t }

let notify_wakeup wakeup =
  Atomic.set wakeup.pending true;
  Eio.Condition.broadcast wakeup.ready

let rec await_wakeup wakeup =
  if Atomic.exchange wakeup.pending false then ()
  else (
    Eio.Condition.await_no_mutex wakeup.ready;
    await_wakeup wakeup)

let subscription_wakeup ~sw ~clock ?websocket ~kind ~reconnects () =
  match websocket with
  | None -> None
  | Some websocket ->
      let wakeup =
        { pending = Atomic.make false; ready = Eio.Condition.create () }
      in
      Ws_subscription.run ~sw ~clock websocket kind
        ~notify:(fun () -> notify_wakeup wakeup)
        ~reconnects;
      Some wakeup

let wait ~clock ~poll_interval_s wakeup =
  match wakeup with
  | None -> Eio.Time.sleep clock poll_interval_s
  | Some wakeup ->
      Eio.Fiber.first
        (fun () -> Eio.Time.sleep clock poll_interval_s)
        (fun () -> await_wakeup wakeup)
      |> ignore

let check_positive_float name value =
  if (not (Float.is_finite value)) || value <= 0. then
    invalid_arg ("Watch." ^ name ^ " must be positive")

let check_positive_int name value =
  if value <= 0 then invalid_arg ("Watch." ^ name ^ " must be positive")

let fetch_by_number provider number =
  match
    Provider.request provider
      (Rpc.Block_by_number { number = Block.Number number })
  with
  | Error _ as error -> error
  | Ok (Some block) -> Ok block.header
  | Ok None ->
      Error
        (Error.Decode
           {
             method_ = "eth_getBlockByNumber";
             reason =
               Format.asprintf "block %s is not available" (Z.to_string number);
           })

let fetch_by_hash provider hash =
  match Provider.request provider (Rpc.Block_by_hash { hash }) with
  | Error _ as error -> error
  | Ok (Some block) -> Ok block.header
  | Ok None ->
      Error
        (Error.Decode
           {
             method_ = "eth_getBlockByHash";
             reason =
               Format.asprintf "block %s is not available" (Hash.to_hex hash);
           })

let prune history threshold =
  let stale =
    Hashtbl.fold
      (fun number _ acc ->
        if Z.compare number threshold <= 0 then number :: acc else acc)
      history []
  in
  List.iter (Hashtbl.remove history) stale

let blocks ~sw ~clock ?(poll_interval_s = default_poll_interval_s)
    ?(reorg_depth = default_reorg_depth) ?from ?websocket provider on_block =
  check_positive_float "poll_interval_s" poll_interval_s;
  check_positive_int "reorg_depth" reorg_depth;
  (match from with
  | Some number when Z.sign number < 0 ->
      invalid_arg "Watch.blocks: from must not be negative"
  | _ -> ());
  let reconnects = Atomic.make 0 in
  let wakeup =
    subscription_wakeup ~sw ~clock ?websocket ~kind:Subscription.New_heads
      ~reconnects ()
  in
  let wait () = wait ~clock ~poll_interval_s wakeup in
  let history = Hashtbl.create (reorg_depth * 2) in
  let remember (header : Block.header) =
    Hashtbl.replace history header.number header;
    prune history (Z.sub header.number (Z.of_int reorg_depth))
  in
  let rec ancestor (header : Block.header) depth =
    if depth <= 0 then None
    else
      match Hashtbl.find_opt history header.number with
      | Some cached when Hash.equal cached.hash header.hash -> Some cached
      | _ -> (
          if Z.equal header.number Z.zero then None
          else
            match fetch_by_hash provider header.parent_hash with
            | Error _ -> None
            | Ok parent -> ancestor parent (depth - 1))
  in
  let rec loop ~start (next : Z.t) (last : Block.header option) =
    match Provider.request provider Rpc.Block_number with
    | Error _ ->
        wait ();
        loop ~start next last
    | Ok head -> (
        if Z.compare next head > 0 then (
          wait ();
          loop ~start next last)
        else
          match fetch_by_number provider next with
          | Error _ ->
              wait ();
              loop ~start next last
          | Ok header -> (
              match last with
              | Some previous
                when Z.equal header.number (Z.add previous.number Z.one)
                     && not (Hash.equal header.parent_hash previous.hash) -> (
                  match ancestor header reorg_depth with
                  | Some common ->
                      loop ~start (Z.add common.number Z.one) (Some common)
                  | None ->
                      Hashtbl.clear history;
                      let fallback =
                        if Z.compare header.number (Z.of_int reorg_depth) > 0
                        then Z.sub header.number (Z.of_int reorg_depth)
                        else Z.zero
                      in
                      loop ~start (Z.max start fallback) None)
              | _ ->
                  on_block header;
                  remember header;
                  loop ~start (Z.add header.number Z.one) (Some header)))
  in
  let resolve_start () =
    match from with
    | Some number -> Ok number
    | None ->
        Result.map
          (fun head -> Z.add head Z.one)
          (Provider.request provider Rpc.Block_number)
  in
  let initial_start = resolve_start () in
  let rec start_loop = function
    | Ok start -> loop ~start start None
    | Error _ ->
        Eio.Time.sleep clock poll_interval_s;
        start_loop (resolve_start ())
  in
  Eio.Fiber.fork ~sw (fun () -> start_loop initial_start)

let resolve_number provider = function
  | Block.Number number -> Ok number
  | Earliest -> Ok Z.zero
  | Latest | Pending -> Provider.request provider Rpc.Block_number
  | (Safe | Finalized) as tag -> (
      match
        Provider.request provider (Rpc.Block_by_number { number = tag })
      with
      | Error _ as error -> error
      | Ok (Some block) -> Ok block.header.number
      | Ok None ->
          Error
            (Error.Decode
               {
                 method_ = "eth_getBlockByNumber";
                 reason = "the requested block is not available";
               }))

let logs ~sw ~clock ?(poll_interval_s = default_poll_interval_s)
    ?(reorg_depth = default_reorg_depth)
    ?(max_blocks_per_poll = default_max_blocks_per_poll) ?websocket provider
    filter on_change =
  check_positive_float "poll_interval_s" poll_interval_s;
  check_positive_int "reorg_depth" reorg_depth;
  check_positive_int "max_blocks_per_poll" max_blocks_per_poll;
  (match filter.Log.block_hash with
  | Some _ ->
      invalid_arg
        "Watch.logs: a block_hash filter is a single block, not a stream"
  | None -> ());
  (match filter.Log.from_block with
  | Some (Block.Number number) when Z.sign number < 0 ->
      invalid_arg "Watch.logs: from_block must not be negative"
  | _ -> ());
  (match filter.Log.to_block with
  | Some (Block.Number number) when Z.sign number < 0 ->
      invalid_arg "Watch.logs: to_block must not be negative"
  | _ -> ());
  let reconnects = Atomic.make 0 in
  let wakeup = ref None in
  let wait () = wait ~clock ~poll_interval_s !wakeup in
  let history = Hashtbl.create (reorg_depth * 2) in
  let emitted = Hashtbl.create (reorg_depth * 4) in
  let log_key (log : Log.t) = (log.block_hash, log.log_index) in
  let emit change =
    match change with
    | Log.Added log ->
        if not (Hashtbl.mem emitted (0, log_key log)) then (
          Hashtbl.replace emitted (0, log_key log) log.block_number;
          Hashtbl.remove emitted (1, log_key log);
          on_change change)
    | Log.Removed log ->
        if not (Hashtbl.mem emitted (1, log_key log)) then (
          Hashtbl.replace emitted (1, log_key log) log.block_number;
          Hashtbl.remove emitted (0, log_key log);
          on_change change)
  in
  let prune_emitted threshold =
    let stale =
      Hashtbl.fold
        (fun key number acc ->
          if Z.compare number threshold <= 0 then key :: acc else acc)
        emitted []
    in
    List.iter (Hashtbl.remove emitted) stale
  in
  let last_reconnect = ref 0 in
  let rewind next (last : Block.header option) =
    match websocket with
    | None -> next
    | Some _ ->
        let generation = Atomic.get reconnects in
        if generation = !last_reconnect then next
        else (
          last_reconnect := generation;
          match last with
          | Some header -> Z.min next header.number
          | None -> next)
  in
  let remember number (header : Block.header) (logs : Log.t list) =
    Hashtbl.replace history number (header, logs);
    let threshold = Z.sub number (Z.of_int reorg_depth) in
    prune history threshold;
    prune_emitted threshold
  in
  let rec ancestor (header : Block.header) depth =
    if depth <= 0 then None
    else
      match Hashtbl.find_opt history header.number with
      | Some (cached, _) when Hash.equal cached.hash header.hash -> Some cached
      | _ -> (
          if Z.equal header.number Z.zero then None
          else
            match fetch_by_hash provider header.parent_hash with
            | Error _ -> None
            | Ok parent -> ancestor parent (depth - 1))
  in
  let remove_after threshold =
    let entries : (Block.header * Log.t list) list =
      Hashtbl.fold
        (fun number (header, logs) acc ->
          if Z.compare number threshold > 0 then (header, logs) :: acc else acc)
        history []
    in
    let entries =
      List.sort
        (fun ((left : Block.header), _) ((right : Block.header), _) ->
          Z.compare right.number left.number)
        entries
    in
    List.iter
      (fun ((header : Block.header), logs) ->
        List.iter (fun log -> emit (Log.Removed log)) (List.rev logs);
        Hashtbl.remove history header.number)
      entries
  in
  let handle_reorg ~start (current : Block.header) =
    let common =
      if Hashtbl.length history = 0 then None else ancestor current reorg_depth
    in
    match common with
    | Some common ->
        remove_after common.number;
        Z.succ common.number
    | None ->
        remove_after Z.minus_one;
        let fallback =
          if Z.compare current.number (Z.of_int reorg_depth) > 0 then
            Z.sub current.number (Z.of_int reorg_depth)
          else Z.zero
        in
        Z.max start fallback
  in
  let resolve_limit () =
    match filter.Log.to_block with
    | None | Some Block.Latest | Some Block.Pending -> Ok None
    | Some Block.Earliest -> Ok (Some Z.zero)
    | Some (Block.Number number) -> Ok (Some number)
    | Some ((Block.Safe | Block.Finalized) as tag) ->
        Result.map Option.some (resolve_number provider tag)
  in
  let limit = resolve_limit () in
  let rec loop ~start limit (next : Z.t) (last : Block.header option) =
    let next = rewind next last in
    match Provider.request provider Rpc.Block_number with
    | Error _ ->
        wait ();
        loop ~start limit next last
    | Ok head -> (
        let reorg =
          match last with
          | None -> `Ok
          | Some previous -> (
              if Z.compare previous.number head > 0 then
                match fetch_by_number provider head with
                | Ok current -> `Reorg current
                | Error _ -> `Unknown
              else
                match fetch_by_number provider previous.number with
                | Ok current ->
                    if Hash.equal current.hash previous.hash then `Ok
                    else `Reorg current
                | Error _ -> `Unknown)
        in
        match reorg with
        | `Unknown ->
            wait ();
            loop ~start limit next last
        | `Reorg current -> (
            match fetch_by_number provider current.number with
            | Error _ ->
                wait ();
                loop ~start limit next last
            | Ok current -> loop ~start limit (handle_reorg ~start current) None
            )
        | `Ok -> (
            let after_limit =
              match limit with
              | Some limit -> Z.compare next limit > 0
              | None -> false
            in
            let to_ =
              match limit with Some limit -> Z.min limit head | None -> head
            in
            if after_limit then ()
            else if Z.compare next to_ > 0 then (
              wait ();
              loop ~start limit next last)
            else
              let last_of_poll =
                Z.add next (Z.of_int (max_blocks_per_poll - 1))
              in
              let to_ = Z.min to_ last_of_poll in
              let request_filter =
                {
                  filter with
                  Log.from_block = Some (Block.Number next);
                  to_block = Some (Block.Number to_);
                  block_hash = None;
                }
              in
              match Provider.request provider (Rpc.Logs request_filter) with
              | Error _ ->
                  wait ();
                  loop ~start limit next last
              | Ok logs -> (
                  let logs_by_block = Hashtbl.create 16 in
                  List.iter
                    (fun log ->
                      let existing =
                        Option.value
                          (Hashtbl.find_opt logs_by_block log.Log.block_number)
                          ~default:[]
                      in
                      Hashtbl.replace logs_by_block log.block_number
                        (log :: existing))
                    logs;
                  let rec emit_block number last =
                    if Z.compare number to_ > 0 then `Done last
                    else
                      match fetch_by_number provider number with
                      | Error _ -> `Done last
                      | Ok header ->
                          let parent_mismatch =
                            match last with
                            | Some (previous : Block.header)
                              when Z.equal header.number
                                     (Z.add previous.number Z.one) ->
                                not
                                  (Hash.equal header.parent_hash previous.hash)
                            | _ -> false
                          in
                          let block_logs =
                            Option.value
                              (Hashtbl.find_opt logs_by_block number)
                              ~default:[]
                            |> List.rev
                          in
                          let hash_mismatch =
                            List.exists
                              (fun (log : Log.t) ->
                                not (Hash.equal log.block_hash header.hash))
                              block_logs
                          in
                          if parent_mismatch || hash_mismatch then `Reorg header
                          else (
                            List.iter
                              (fun log ->
                                if log.Log.removed then emit (Log.Removed log)
                                else emit (Log.Added log))
                              block_logs;
                            remember number header block_logs;
                            emit_block (Z.add number Z.one) (Some header))
                  in
                  match emit_block next last with
                  | `Reorg header ->
                      loop ~start limit (handle_reorg ~start header) None
                  | `Done (Some header) when Z.compare header.number next >= 0
                    ->
                      loop ~start limit
                        (Z.add header.number Z.one)
                        (Some header)
                  | `Done _ ->
                      wait ();
                      loop ~start limit next last)))
  in
  let resolve_start () =
    match filter.Log.from_block with
    | None | Some Block.Latest | Some Block.Pending ->
        Provider.request provider Rpc.Block_number
    | Some Block.Earliest -> Ok Z.zero
    | Some (Block.Number number) -> Ok number
    | Some ((Block.Safe | Block.Finalized) as tag) ->
        resolve_number provider tag
  in
  let initial_start = resolve_start () in
  let rec start_loop start_result limit_result =
    match (start_result, limit_result) with
    | Ok start, Ok limit -> loop ~start limit start None
    | _ ->
        Eio.Time.sleep clock poll_interval_s;
        let start_result =
          match start_result with
          | Ok _ as resolved -> resolved
          | Error _ -> resolve_start ()
        in
        let limit_result =
          match limit_result with
          | Ok _ as resolved -> resolved
          | Error _ -> resolve_limit ()
        in
        start_loop start_result limit_result
  in
  let exception Watcher_done in
  Eio.Fiber.fork ~sw (fun () ->
      try
        Eio.Switch.run @@ fun watch_sw ->
        wakeup :=
          subscription_wakeup ~sw:watch_sw ~clock ?websocket
            ~kind:(Subscription.Logs filter) ~reconnects ();
        start_loop initial_start limit;
        if Option.is_some !wakeup then Eio.Switch.fail watch_sw Watcher_done
      with Watcher_done -> ())
