module Event = Wei.Event
module Log = Wei.Log
module Hash = Wei.Hash
module Address = Wei.Address
module Block = Wei.Block
module Rpc = Wei.Rpc
module Provider = Wei_eio.Provider
module Pool = Camavel_db.Pool
module Tx = Camavel_db.Tx
module Query = Camavel_db.Query
module Jobs = Camavel_db.Jobs
module Schedule = Camavel.Schedule
module Contract = Camavel_shared.Contract

module type EVENT = sig
  type t

  val filter : unit -> Log.filter
  val decode : Log.t -> (t, Event.error) result
end

type finality = [ `Finalized | `Latest ]

type reverted = Wei_eio.Reorg.reverted = {
  block_number : int64;
  block_hash : Hash.t;
}

type packed =
  | Pack :
      (module EVENT with type t = 'event) * (Tx.t -> Log.t -> 'event -> unit)
      -> packed

type t = {
  name : string;
  provider : Provider.t;
  contract : Wei.Contract.t;
  packed : packed;
  on_revert : Tx.t -> reverted -> unit;
  start_block : int64;
  range : int;
  poll_interval_s : int;
  finality : finality;
  queue : string;
}

type cursor = { number : int64; hash : Hash.t }

type plan = {
  reverts : reverted list;
  before : cursor option;
  anchor : cursor option;
  from_block : int64;
  to_block : int64;
  cursor_after : cursor option;
  follow : bool;
}

let equal_cursor left right =
  Int64.equal left.number right.number && Hash.equal left.hash right.hash

let module_path = "overlays/wei_camavel/indexer.ml"

let select_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? Caqti_type.(t2 int64 string))
    @@ "SELECT block_number, block_hash FROM wei_indexer_cursors WHERE \
        event_name = ? AND contract_address = ?")

let select_for_update_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? Caqti_type.(t2 int64 string))
    @@ "SELECT block_number, block_hash FROM wei_indexer_cursors WHERE \
        event_name = ? AND contract_address = ? FOR UPDATE")

let lock_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int)
    @@ "SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended(?, 0))) \
        AS wei_indexer_lock")

let upsert_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string int64 string) ->. Caqti_type.unit)
    @@ "INSERT INTO wei_indexer_cursors (event_name, contract_address, \
        block_number, block_hash) VALUES (?, ?, ?, ?) ON CONFLICT (event_name, \
        contract_address) DO UPDATE SET block_number = excluded.block_number, \
        block_hash = excluded.block_hash")

let delete_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->. Caqti_type.unit)
    @@ "DELETE FROM wei_indexer_cursors WHERE event_name = ? AND \
        contract_address = ?")

let registered_mutex = Mutex.create ()
let registered = Atomic.make false

let ensure_registered () =
  if not (Atomic.get registered) then (
    Mutex.lock registered_mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock registered_mutex)
      (fun () ->
        if not (Atomic.get registered) then (
          ignore
            (Camavel_db.Query_registry.register ~dialects:`Both
               ~name:"Wei_camavel.Indexer.select" ~module_path select_req);
          ignore
            (Camavel_db.Query_registry.register ~dialects:`Postgres_only
               ~name:"Wei_camavel.Indexer.select_for_update" ~module_path
               select_for_update_req);
          ignore
            (Camavel_db.Query_registry.register ~dialects:`Postgres_only
               ~name:"Wei_camavel.Indexer.lock" ~module_path lock_req);
          ignore
            (Camavel_db.Query_registry.register ~dialects:`Both
               ~name:"Wei_camavel.Indexer.upsert" ~module_path upsert_req);
          ignore
            (Camavel_db.Query_registry.register ~dialects:`Both
               ~name:"Wei_camavel.Indexer.delete" ~module_path delete_req);
          Atomic.set registered true)))

let migrations_dir = "overlays/wei_camavel/migrations"

let contract_address indexer =
  Address.to_hex (Wei.Contract.address indexer.contract)

let hash_of_hex ~what text =
  match Hash.of_hex text with
  | Ok hash -> Ok hash
  | Error error ->
      Error
        (Format.asprintf "invalid %s cursor hash: %a" what Hash.pp_error error)

let read_cursor pool indexer =
  match
    Query.On_pool.find_opt ~name:"Wei_camavel.Indexer.select" pool select_req
      (indexer.name, contract_address indexer)
  with
  | None -> Ok None
  | Some (number, text) -> (
      match hash_of_hex ~what:"stored" text with
      | Ok hash -> Ok (Some { number; hash })
      | Error _ as error -> error)

let read_cursor_tx tx indexer =
  let name, request =
    match Tx.dialect tx with
    | Camavel_db.Dialect.Postgres ->
        ("Wei_camavel.Indexer.select_for_update", select_for_update_req)
    | Camavel_db.Dialect.Sqlite -> ("Wei_camavel.Indexer.select", select_req)
  in
  match
    Query.find_opt ~name tx request (indexer.name, contract_address indexer)
  with
  | None -> Ok None
  | Some (number, text) -> (
      match hash_of_hex ~what:"stored" text with
      | Ok hash -> Ok (Some { number; hash })
      | Error _ as error -> error)

let write_cursor tx indexer cursor =
  Query.exec ~name:"Wei_camavel.Indexer.upsert" tx upsert_req
    ( indexer.name,
      contract_address indexer,
      cursor.number,
      Hash.to_hex cursor.hash )

let clear_cursor tx indexer =
  Query.exec ~name:"Wei_camavel.Indexer.delete" tx delete_req
    (indexer.name, contract_address indexer)

let lock indexer tx =
  match Tx.dialect tx with
  | Camavel_db.Dialect.Postgres ->
      ignore
        (Query.find ~name:"Wei_camavel.Indexer.lock" tx lock_req indexer.name)
  | Camavel_db.Dialect.Sqlite -> ()

let provider_error error = Format.asprintf "%a" Wei.Error.pp error

let block_by_number indexer number =
  match
    Provider.request indexer.provider
      (Rpc.Block_by_number { number = Block.Number number })
  with
  | Ok (Some block) -> Ok block.header
  | Ok None ->
      Error (Printf.sprintf "block %s is unavailable" (Z.to_string number))
  | Error error -> Error (provider_error error)

let target_header indexer =
  let tag =
    match indexer.finality with
    | `Finalized -> Block.Finalized
    | `Latest -> Block.Latest
  in
  match
    Provider.request indexer.provider (Rpc.Block_by_number { number = tag })
  with
  | Ok (Some block) -> Ok block.header
  | Ok None -> Error "the target block is unavailable"
  | Error error -> Error (provider_error error)

let range_end indexer start target =
  if Int64.compare start target > 0 then Int64.pred start
  else
    let span = Int64.of_int (max 0 (indexer.range - 1)) in
    if Int64.compare (Int64.sub target start) span <= 0 then target
    else Int64.add start span

let target_number (target : Block.header) =
  if Z.sign target.number < 0 || not (Z.fits_int64 target.number) then
    Error "the target block number is outside int64 range"
  else Ok (Z.to_int64 target.number)

let next_block number =
  if Int64.equal number Int64.max_int then
    Error "the indexer cursor reached Int64.max_int"
  else Ok (Int64.succ number)

let hash_at indexer ~target_num (target : Block.header) number =
  if Int64.equal target_num number then Ok target.hash
  else
    match block_by_number indexer (Z.of_int64 number) with
    | Error _ as error -> error
    | Ok block -> Ok block.hash

let make_plan indexer ~before ~reverts ~rewind_to ~from_block
    ~(target : Block.header) =
  let ( let* ) = Result.bind in
  let* target_num = target_number target in
  let to_block = range_end indexer from_block target_num in
  let anchor = match reverts with [] -> before | _ -> rewind_to in
  let* cursor_after =
    if Int64.compare to_block from_block < 0 then Ok rewind_to
    else
      let* hash = hash_at indexer ~target_num target to_block in
      Ok (Some { number = to_block; hash })
  in
  Ok
    {
      reverts;
      before;
      anchor;
      from_block;
      to_block;
      cursor_after;
      follow = Int64.compare to_block target_num < 0;
    }

let build_plan indexer pool =
  let ( let* ) = Result.bind in
  let* before = read_cursor pool indexer in
  let* target = target_header indexer in
  match before with
  | None ->
      make_plan indexer ~before:None ~reverts:[] ~rewind_to:None
        ~from_block:indexer.start_block ~target
  | Some cursor ->
      let* reverts, common =
        match
          Wei_eio.Reorg.find_common indexer.provider
            ~start_block:indexer.start_block
            ~cursor:(cursor.number, cursor.hash)
        with
        | Ok result -> Ok result
        | Error error -> Error (provider_error error)
      in
      let rewind_to =
        Option.map (fun (number, hash) -> { number; hash }) common
      in
      let* from_block =
        match reverts with
        | [] -> next_block cursor.number
        | _ -> (
            match rewind_to with
            | Some common -> next_block common.number
            | None -> Ok indexer.start_block)
      in
      make_plan indexer ~before ~reverts ~rewind_to ~from_block ~target

let decode_logs indexer logs =
  let (Pack ((module E), on_event)) = indexer.packed in
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | log :: rest -> (
        match E.decode log with
        | Ok event -> loop ((fun tx -> on_event tx log event) :: acc) rest
        | Error error ->
            Error
              (Format.asprintf "event decode failed at block %s log %s: %a"
                 (Z.to_string log.Log.block_number)
                 (Z.to_string log.Log.log_index)
                 Event.pp_error error))
  in
  loop [] logs

let fetch_logs indexer plan =
  if Int64.compare plan.from_block plan.to_block > 0 then Ok []
  else
    let (Pack ((module E), _)) = indexer.packed in
    let base = E.filter () in
    let filter =
      {
        base with
        address = [ Wei.Contract.address indexer.contract ];
        from_block = Some (Block.Number (Z.of_int64 plan.from_block));
        to_block = Some (Block.Number (Z.of_int64 plan.to_block));
        block_hash = None;
      }
    in
    match Provider.request indexer.provider (Rpc.Logs filter) with
    | Ok logs -> Ok logs
    | Error error -> Error (provider_error error)

let verify_plan_after_fetch indexer plan logs =
  let checked = Hashtbl.create 16 in
  let check_canonical number expected_hash =
    match Hashtbl.find_opt checked number with
    | Some cached_hash -> Ok (Hash.equal cached_hash expected_hash)
    | None -> (
        match block_by_number indexer (Z.of_int64 number) with
        | Error _ as error -> error
        | Ok header ->
            Hashtbl.replace checked number header.hash;
            Ok (Hash.equal header.hash expected_hash))
  in
  let ( let* ) = Result.bind in
  let* anchor_ok =
    match plan.anchor with
    | None -> Ok true
    | Some anchor -> check_canonical anchor.number anchor.hash
  in
  if not anchor_ok then Ok `Stale
  else
    let* end_ok =
      match plan.cursor_after with
      | None -> Ok true
      | Some cursor -> check_canonical cursor.number cursor.hash
    in
    if not end_ok then Ok `Stale
    else
      let rec check_logs = function
        | [] -> Ok `Consistent
        | (log : Log.t) :: rest ->
            if log.removed then Ok `Stale
            else if not (Z.fits_int64 log.block_number) then
              Error "eth_getLogs returned a block number above int64"
            else
              let number = Z.to_int64 log.block_number in
              if
                Int64.compare number plan.from_block < 0
                || Int64.compare number plan.to_block > 0
              then
                Error
                  "eth_getLogs returned a log outside the requested block range"
              else
                let* log_ok = check_canonical number log.block_hash in
                if not log_ok then Ok `Stale else check_logs rest
      in
      check_logs logs

let rec apply indexer pool plan handlers =
  let transaction tx =
    lock indexer tx;
    match read_cursor_tx tx indexer with
    | Error message -> Error message
    | Ok current when not (Option.equal equal_cursor current plan.before) ->
        Error "the indexer cursor moved; retrying"
    | Ok _ ->
        List.iter (indexer.on_revert tx) plan.reverts;
        List.iter (fun handler -> handler tx) handlers;
        (match plan.cursor_after with
        | Some cursor -> write_cursor tx indexer cursor
        | None -> clear_cursor tx indexer);
        (if plan.follow then
           let available_at =
             match
               Ptime.add_span (Ptime_clock.now ())
                 (Ptime.Span.of_int_s (max 1 indexer.poll_interval_s))
             with
             | Some time -> Some time
             | None -> None
           in
           ignore (Jobs.enqueue ?available_at tx (job indexer) indexer.name));
        Ok ()
  in
  match Tx.transaction pool transaction with
  | result -> result
  | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
  | exception (Eio.Exn.Multiple _ as exn) -> raise exn
  | exception error -> Error (Printexc.to_string error)

and job indexer =
  Jobs.make_spec
    ~name:("wei.indexer." ^ indexer.name)
    ~queue:indexer.queue ~contract:Contract.string
    ~encode_json:(fun payload -> `String payload)
    ~decode_json:(function
      | `String payload when String.equal payload indexer.name -> Ok payload
      | _ -> Error "expected this indexer's name")
    ~handler:(fun pool payload ->
      if String.equal payload indexer.name then run indexer pool
      else Error "indexer name mismatch")
    ()

and run indexer pool =
  ensure_registered ();
  let rec fetch_consistent remaining =
    if remaining <= 0 then
      Error "chain reorganized repeatedly while fetching logs; retrying"
    else
      match build_plan indexer pool with
      | Error _ as error -> error
      | Ok plan -> (
          match fetch_logs indexer plan with
          | Error _ as error -> error
          | Ok logs -> (
              match verify_plan_after_fetch indexer plan logs with
              | Error _ as error -> error
              | Ok `Stale -> fetch_consistent (remaining - 1)
              | Ok `Consistent -> (
                  match decode_logs indexer logs with
                  | Error _ as error -> error
                  | Ok handlers -> apply indexer pool plan handlers)))
  in
  fetch_consistent 3

let task indexer =
  Schedule.Task.job
    ~name:("wei.indexer." ^ indexer.name)
    ~description:("Index " ^ indexer.name) ~schedule:Schedule.Cron.every_minute
    ~overlap:(Schedule.Without_overlapping { lease_s = 300 })
    (job indexer)
    (fun ~now:_ -> indexer.name)

let valid_name name =
  let length = String.length name in
  if length = 0 || length > 128 then false
  else
    let valid_start = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
    let allowed = function
      | 'a' .. 'z' | '0' .. '9' | '.' | '_' | ':' | '-' -> true
      | _ -> false
    in
    valid_start name.[0] && String.for_all allowed name

let make ?(start_block = 0L) ?(range = 1_000) ?(poll_interval_s = 12)
    ?(finality = `Finalized) ?(queue = "default") ~name ~provider ~contract
    ~event ~on_event ~on_revert () =
  if Int64.compare start_block 0L < 0 then
    invalid_arg "Wei_camavel.Indexer.make: start_block must be non-negative";
  if range < 1 then
    invalid_arg "Wei_camavel.Indexer.make: range must be positive";
  if poll_interval_s < 1 then
    invalid_arg "Wei_camavel.Indexer.make: poll_interval_s must be positive";
  if not (valid_name name) then
    invalid_arg
      "Wei_camavel.Indexer.make: name must match ^[a-z0-9][a-z0-9._:-]{0,127}$";
  Jobs.validate_queue_name queue;
  ensure_registered ();
  {
    name;
    provider;
    contract;
    packed = Pack (event, on_event);
    on_revert;
    start_block;
    range;
    poll_interval_s;
    finality;
    queue;
  }
