open Wei

let default_poll_interval_s = 1.0
let default_reorg_depth = 64
let default_max_blocks_per_poll = 100

let check_positive_float name value =
  if value <= 0. then invalid_arg ("Watch." ^ name ^ " must be positive")

let check_positive_int name value =
  if value <= 0 then invalid_arg ("Watch." ^ name ^ " must be positive")

let sleep clock seconds = Eio.Time.sleep clock seconds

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
    ?(reorg_depth = default_reorg_depth) ?from provider on_block =
  check_positive_float "poll_interval_s" poll_interval_s;
  check_positive_int "reorg_depth" reorg_depth;
  (match from with
  | Some number when Z.sign number < 0 ->
      invalid_arg "Watch.blocks: from must not be negative"
  | _ -> ());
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
  let rec loop (next : Z.t) (last : Block.header option) =
    match Provider.request provider Rpc.Block_number with
    | Error _ ->
        sleep clock poll_interval_s;
        loop next last
    | Ok head -> (
        if Z.compare next head > 0 then (
          sleep clock poll_interval_s;
          loop next last)
        else
          match fetch_by_number provider next with
          | Error _ ->
              sleep clock poll_interval_s;
              loop next last
          | Ok header -> (
              match last with
              | Some previous
                when Z.equal header.number (Z.add previous.number Z.one)
                     && not (Hash.equal header.parent_hash previous.hash) -> (
                  match ancestor header reorg_depth with
                  | Some common ->
                      loop (Z.add common.number Z.one) (Some common)
                  | None ->
                      Hashtbl.clear history;
                      let restart =
                        if Z.compare header.number (Z.of_int reorg_depth) > 0
                        then Z.sub header.number (Z.of_int reorg_depth)
                        else Z.zero
                      in
                      loop restart None)
              | _ ->
                  on_block header;
                  remember header;
                  loop (Z.add header.number Z.one) (Some header)))
  in
  let start =
    match from with
    | Some number -> number
    | None -> (
        match Provider.request provider Rpc.Block_number with
        | Error _ -> Z.zero
        | Ok head -> Z.add head Z.one)
  in
  Eio.Fiber.fork ~sw (fun () -> loop start None)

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
    ?(max_blocks_per_poll = default_max_blocks_per_poll) provider filter
    on_change =
  check_positive_float "poll_interval_s" poll_interval_s;
  check_positive_int "reorg_depth" reorg_depth;
  check_positive_int "max_blocks_per_poll" max_blocks_per_poll;
  (match filter.Log.block_hash with
  | Some _ ->
      invalid_arg
        "Watch.logs: a block_hash filter is a single block, not a stream"
  | None -> ());
  let history = Hashtbl.create (reorg_depth * 2) in
  let remember number (header : Block.header) (logs : Log.t list) =
    Hashtbl.replace history number (header, logs);
    prune history (Z.sub number (Z.of_int reorg_depth))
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
        List.iter (fun log -> on_change (Log.Removed log)) (List.rev logs);
        Hashtbl.remove history header.number)
      entries
  in
  let handle_reorg (current : Block.header) =
    match ancestor current reorg_depth with
    | Some common ->
        remove_after common.number;
        Z.succ common.number
    | None ->
        remove_after Z.minus_one;
        if Z.compare current.number (Z.of_int reorg_depth) > 0 then
          Z.sub current.number (Z.of_int reorg_depth)
        else Z.zero
  in
  let limit =
    match filter.Log.to_block with
    | None | Some Block.Latest | Some Block.Pending -> None
    | Some Block.Earliest -> Some Z.zero
    | Some (Block.Number number) -> Some number
    | Some ((Block.Safe | Block.Finalized) as tag) -> (
        match resolve_number provider tag with
        | Ok number -> Some number
        | Error _ -> None)
  in
  let rec loop (next : Z.t) (last : Block.header option) =
    match Provider.request provider Rpc.Block_number with
    | Error _ ->
        sleep clock poll_interval_s;
        loop next last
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
            sleep clock poll_interval_s;
            loop next last
        | `Reorg current -> (
            match fetch_by_number provider current.number with
            | Error _ ->
                sleep clock poll_interval_s;
                loop next last
            | Ok current -> loop (handle_reorg current) None)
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
              sleep clock poll_interval_s;
              loop next last)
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
                  sleep clock poll_interval_s;
                  loop next last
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
                  let rec emit number last =
                    if Z.compare number to_ > 0 then last
                    else
                      match fetch_by_number provider number with
                      | Error _ -> last
                      | Ok header ->
                          let block_logs =
                            Option.value
                              (Hashtbl.find_opt logs_by_block number)
                              ~default:[]
                            |> List.rev
                          in
                          List.iter
                            (fun log ->
                              if log.Log.removed then
                                on_change (Log.Removed log)
                              else on_change (Log.Added log))
                            block_logs;
                          remember number header block_logs;
                          emit (Z.add number Z.one) (Some header)
                  in
                  let last = emit next last in
                  match last with
                  | Some header when Z.compare header.number next >= 0 ->
                      loop (Z.add header.number Z.one) last
                  | _ ->
                      sleep clock poll_interval_s;
                      loop next last)))
  in
  let start =
    match filter.Log.from_block with
    | None | Some Block.Latest | Some Block.Pending -> (
        match Provider.request provider Rpc.Block_number with
        | Error _ -> Z.zero
        | Ok head -> head)
    | Some Block.Earliest -> Z.zero
    | Some (Block.Number number) -> number
    | Some ((Block.Safe | Block.Finalized) as tag) -> (
        match resolve_number provider tag with
        | Ok number -> number
        | Error _ -> (
            match Provider.request provider Rpc.Block_number with
            | Ok head -> head
            | Error _ -> Z.zero))
  in
  if Z.sign start < 0 then
    invalid_arg "Watch.logs: from_block must not be negative";
  (match limit with
  | Some number when Z.sign number < 0 ->
      invalid_arg "Watch.logs: to_block must not be negative"
  | _ -> ());
  if Z.sign start < 0 then
    invalid_arg "Watch.logs: from_block must not be negative";
  (match limit with
  | Some number when Z.sign number < 0 ->
      invalid_arg "Watch.logs: to_block must not be negative"
  | _ -> ());
  Eio.Fiber.fork ~sw (fun () -> loop start None)
