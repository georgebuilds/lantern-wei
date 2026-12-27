module Indexer = Wei_camavel.Indexer
module Contract = Wei.Contract
module Provider = Wei_eio.Provider
module Db_harness = Camavel_test.Db_harness
module Fake_chain = Wei_camavel_test_support.Fake_chain
module Transfer = Wei_camavel_test_support.Transfer
module Ledger = Wei_camavel_test_support.Ledger

let u256 value =
  match Wei.U256.of_int value with
  | Ok value -> value
  | Error _ -> failwith "bad uint256"

let address = Fake_chain.address
let token = Contract.at (address 999)
let transfer from to_ value = (address from, address to_, u256 value)

let initial_entries =
  [
    (1L, 101, [ transfer 1 2 10 ]);
    (2L, 102, [ transfer 2 3 20 ]);
    (3L, 103, [ transfer 3 4 30 ]);
  ]

let four_block_entries = initial_entries @ [ (4L, 104, [ transfer 4 5 40 ]) ]

let make_provider ?block_available ?on_get_logs chain =
  match
    Provider.create (Fake_chain.transport ?block_available ?on_get_logs chain)
  with
  | Ok provider -> provider
  | Error error -> Alcotest.failf "provider: %a" Wei.Error.pp error

let make_indexer ?(finality = `Latest) ?(name = "test-transfers") ?(range = 100)
    ?(start_block = 0L) ?block_available ?on_get_logs chain ledger =
  Indexer.make ~name
    ~provider:(make_provider ?block_available ?on_get_logs chain)
    ~contract:token
    ~event:(module Transfer)
    ~on_event:(Ledger.on_event ledger) ~on_revert:(Ledger.on_revert ledger)
    ~finality ~range ~start_block ()

let migrations_dir =
  match
    List.find_opt Sys.file_exists
      [ "../migrations"; "migrations"; "overlays/wei_camavel/migrations" ]
  with
  | Some path -> path
  | None -> Alcotest.fail "the overlay migrations directory is missing"

let run indexer pool =
  match Indexer.run indexer pool with
  | Ok () -> ()
  | Error message -> Alcotest.failf "indexer run failed: %s" message

let test_exactly_once_and_restart pool =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:3L initial_entries;
  let ledger = Ledger.create () in
  let indexer = make_indexer chain ledger in
  (fun () ->
    run indexer pool;
    Alcotest.(check int) "three events" 3 (Ledger.applied_count ledger);
    Alcotest.(check int)
      "each applied once" 3
      (Ledger.total_applications ledger);
    run indexer pool;
    Alcotest.(check int)
      "repeat does not duplicate" 3
      (Ledger.total_applications ledger);
    let restarted = make_indexer chain ledger in
    run restarted pool;
    Alcotest.(check int)
      "restart survives the cursor" 3
      (Ledger.total_applications ledger))
    ()

let test_storage_rollback_and_retry pool =
  let module Query = Camavel_db.Query in
  let open Caqti_request.Infix in
  let open Caqti_type in
  Query.On_pool.exec pool
    ((unit ->. unit)
   @@ "CREATE TABLE test_transfers (block_number BIGINT PRIMARY KEY)")
    ();
  let insert_transfer =
    (int64 ->. unit) @@ "INSERT INTO test_transfers (block_number) VALUES (?)"
  in
  let cursor =
    (unit ->! t2 int64 string)
    @@ "SELECT block_number, block_hash FROM wei_indexer_cursors"
  in
  let transfers =
    (unit ->* int64)
    @@ "SELECT block_number FROM test_transfers ORDER BY block_number"
  in
  let chain = Fake_chain.create () in
  let make ?fail_at () =
    Indexer.make ~name:"storage-test" ~provider:(make_provider chain)
      ~contract:token
      ~event:(module Transfer)
      ~on_event:(fun tx (log : Wei.Log.t) _event ->
        let block = Z.to_int64 log.block_number in
        Query.exec tx insert_transfer block;
        if fail_at = Some block then failwith "fixture handler failed")
      ~on_revert:(fun _tx _reverted -> ())
      ~finality:`Latest ~range:10 ~start_block:1L ()
  in
  let check_storage label number hash_seed applied =
    Alcotest.(check (pair int64 string))
      (label ^ ": cursor")
      (number, Printf.sprintf "0x%064x" hash_seed)
      (Query.On_pool.find pool cursor ());
    Alcotest.(check (list int64))
      (label ^ ": stored events")
      applied
      (Query.On_pool.collect_list pool transfers ())
  in
  Fake_chain.set_chain chain ~finalized:1L
    (List.filter (fun (n, _, _) -> n = 1L) initial_entries);
  run (make ()) pool;
  check_storage "first commit" 1L 101 [ 1L ];
  Fake_chain.set_chain chain ~finalized:3L initial_entries;
  (match Indexer.run (make ~fail_at:3L ()) pool with
  | Error message ->
      Alcotest.(check string)
        "handler error" "Failure(\"fixture handler failed\")" message
  | Ok () -> Alcotest.fail "failed handler committed the indexer batch");
  check_storage "after rollback" 1L 101 [ 1L ];
  run (make ()) pool;
  check_storage "after retry" 3L 103 [ 1L; 2L; 3L ];
  run (make ()) pool;
  check_storage "after restart" 3L 103 [ 1L; 2L; 3L ]

let test_reorganization pool =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:4L four_block_entries;
  let ledger = Ledger.create () in
  let indexer = make_indexer chain ledger in
  (fun () ->
    run indexer pool;
    Alcotest.(check int) "four events" 4 (Ledger.applied_count ledger);
    Ledger.clear_reverts ledger;
    Fake_chain.set_chain chain ~finalized:3L
      [
        (1L, 101, [ transfer 1 2 10 ]);
        (2L, 102, [ transfer 2 3 20 ]);
        (3L, 203, [ transfer 7 8 70 ]);
      ];
    run indexer pool;
    Alcotest.(check (list int64))
      "reverted newest first" [ 4L; 3L ]
      (Ledger.reverted_blocks ledger);
    Alcotest.(check int) "three live events" 3 (Ledger.applied_count ledger);
    Alcotest.(check int)
      "no event applied twice" 3
      (Ledger.total_applications ledger))
    ()

let test_finalized_default pool =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:3L
    (initial_entries
    @ [ (4L, 104, [ transfer 4 5 40 ]); (5L, 105, [ transfer 5 6 50 ]) ]);
  let ledger = Ledger.create () in
  let indexer = make_indexer ~finality:`Finalized chain ledger in
  (fun () ->
    run indexer pool;
    Alcotest.(check int) "only finalized blocks" 3 (Ledger.applied_count ledger);
    run indexer pool;
    Alcotest.(check int)
      "still only finalized blocks" 3
      (Ledger.total_applications ledger))
    ()

let test_requires_range_end_hash pool =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:1L
    (List.filter (fun (n, _, _) -> n = 1L) initial_entries);
  let hide_header = ref false in
  let block_available number = not (!hide_header && number = 2L) in
  let ledger = Ledger.create () in
  let indexer =
    make_indexer ~range:1 ~start_block:1L ~block_available chain ledger
  in
  run indexer pool;
  Fake_chain.set_chain chain ~finalized:3L initial_entries;
  hide_header := true;
  let outcome = Indexer.run indexer pool in
  Alcotest.(check int)
    "only the prior range applied" 1
    (Ledger.total_applications ledger);
  (match outcome with
  | Error message ->
      Alcotest.(check string) "lookup failure" "block 2 is unavailable" message
  | Ok () -> Alcotest.fail "the range needs a cursor hash");
  hide_header := false;
  Fake_chain.set_chain chain ~finalized:2L
    (List.filter (fun (n, _, _) -> n <= 2L) initial_entries);
  run indexer pool;
  Fake_chain.set_chain chain ~finalized:3L initial_entries;
  run indexer pool;
  Alcotest.(check int)
    "each block applied once after retry" 3
    (Ledger.total_applications ledger)

let test_reorg_between_plan_and_get_logs pool =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:2L initial_entries;
  let reorg_next_logs = ref false in
  let on_get_logs () =
    if !reorg_next_logs then (
      reorg_next_logs := false;
      Fake_chain.set_chain chain ~finalized:2L
        [
          (1L, 101, [ transfer 1 2 10 ]);
          (2L, 102, [ transfer 2 3 20 ]);
          (3L, 203, [ transfer 7 8 70 ]);
          (4L, 204, [ transfer 8 9 80 ]);
        ])
  in
  let ledger = Ledger.create () in
  let indexer = make_indexer ~on_get_logs chain ledger in
  run indexer pool;
  Alcotest.(check int) "initial three events" 3 (Ledger.applied_count ledger);
  Ledger.clear_reverts ledger;
  (* Advance Chain A to block 4 so planning captures block 4 seed 104, then
     trigger a reorg replacing blocks 3 and 4 right before eth_getLogs runs. *)
  Fake_chain.set_chain chain ~finalized:2L four_block_entries;
  reorg_next_logs := true;
  run indexer pool;
  Alcotest.(check (list int64))
    "orphaned block 3 reverted" [ 3L ]
    (Ledger.reverted_blocks ledger);
  Alcotest.(check int) "four canonical events" 4 (Ledger.applied_count ledger);
  Alcotest.(check int)
    "each canonical event applied once" 4
    (Ledger.total_applications ledger);
  (* A follow-up run must see a consistent cursor and apply nothing twice. *)
  run indexer pool;
  Alcotest.(check int)
    "follow-up run does not duplicate events" 4
    (Ledger.total_applications ledger)

let indexer_query_names () =
  Camavel_db.Query_registry.all ()
  |> List.filter_map (fun (Camavel_db.Query_registry.Entry entry) ->
      if String.starts_with ~prefix:"Wei_camavel.Indexer." entry.name then
        Some entry.name
      else None)

let test_lazy_query_registry () =
  Alcotest.(check (list string))
    "queries are not registered before Indexer.make" [] (indexer_query_names ());
  let chain = Fake_chain.create () in
  let ledger = Ledger.create () in
  ignore (make_indexer chain ledger : Indexer.t);
  let names = List.sort String.compare (indexer_query_names ()) in
  Alcotest.(check (list string))
    "all five indexer queries register on first make"
    [
      "Wei_camavel.Indexer.delete";
      "Wei_camavel.Indexer.lock";
      "Wei_camavel.Indexer.select";
      "Wei_camavel.Indexer.select_for_update";
      "Wei_camavel.Indexer.upsert";
    ]
    names;
  ignore (make_indexer chain ledger : Indexer.t);
  Alcotest.(check int)
    "repeated make does not duplicate registrations" 5
    (List.length (indexer_query_names ()))

let test_cancellation_propagates pool =
  let chain = Fake_chain.create () in
  Fake_chain.set_chain chain ~finalized:1L
    (List.filter (fun (n, _, _) -> n = 1L) initial_entries);
  let indexer =
    Indexer.make ~name:"cancel-test" ~provider:(make_provider chain)
      ~contract:token
      ~event:(module Transfer)
      ~on_event:(fun _tx _log _event ->
        raise (Eio.Cancel.Cancelled (Failure "cancelled")))
      ~on_revert:(fun _tx _reverted -> ())
      ~finality:`Latest ~range:10 ~start_block:0L ()
  in
  match Indexer.run indexer pool with
  | Ok () -> Alcotest.fail "expected Eio.Cancel.Cancelled to propagate"
  | Error message ->
      Alcotest.failf "cancellation was swallowed as Error: %s" message
  | exception Eio.Cancel.Cancelled _ -> ()

let make_block_json ~number_hex ~hash_hex =
  let zero = "0x" ^ String.make 64 '0' in
  let bloom = "0x" ^ String.make 512 '0' in
  `Assoc
    [
      ("number", `String number_hex);
      ("hash", `String hash_hex);
      ("parentHash", `String zero);
      ("timestamp", `String "0x1");
      ("gasLimit", `String "0x1c9c380");
      ("gasUsed", `String "0x0");
      ("miner", `String ("0x" ^ String.make 40 '0'));
      ("stateRoot", `String hash_hex);
      ("transactionsRoot", `String hash_hex);
      ("receiptsRoot", `String hash_hex);
      ("logsBloom", `String bloom);
      ("difficulty", `String "0x0");
      ("mixHash", `String hash_hex);
      ("nonce", `String "0x0000000000000000");
      ("extraData", `String "0x");
      ("transactions", `List []);
    ]

let test_int64_block_bounds pool =
  let hash_hex = "0x" ^ String.make 63 '0' ^ "1" in
  let rpc_transport ~name handler =
    Wei_eio.Transport.of_fun ~name (fun body ->
        let fields =
          match Yojson.Safe.from_string body with `Assoc f -> f | _ -> []
        in
        let id = Option.value ~default:`Null (List.assoc_opt "id" fields) in
        let meth =
          match List.assoc_opt "method" fields with
          | Some (`String m) -> m
          | _ -> ""
        in
        let result =
          match meth with
          | "eth_chainId" -> `String "0x1"
          | other -> handler other
        in
        Ok
          (Yojson.Safe.to_string
             (`Assoc
                [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])))
  in
  let oversized_transport =
    rpc_transport ~name:"oversized-block" (function
      | "eth_getBlockByNumber" ->
          make_block_json ~number_hex:"0x8000000000000000" ~hash_hex
      | other -> Alcotest.failf "unexpected method: %s" other)
  in
  let oversized_provider =
    match Provider.create oversized_transport with
    | Ok provider -> provider
    | Error error -> Alcotest.failf "provider: %a" Wei.Error.pp error
  in
  let oversized_indexer =
    Indexer.make ~name:"oversized-block" ~provider:oversized_provider
      ~contract:token
      ~event:(module Transfer)
      ~on_event:(fun _tx _log _event -> ())
      ~on_revert:(fun _tx _reverted -> ())
      ~finality:`Latest ~range:10 ~start_block:0L ()
  in
  (match Indexer.run oversized_indexer pool with
  | Error message ->
      Alcotest.(check string)
        "oversized target block returns Error"
        "the target block number is outside int64 range" message
  | Ok () -> Alcotest.fail "oversized block number must fail");
  let max_block = Int64.max_int in
  let prev_block = Int64.pred max_block in
  let boundary_transport =
    rpc_transport ~name:"max-int64-block" (function
      | "eth_getBlockByNumber" ->
          make_block_json ~number_hex:"0x7fffffffffffffff" ~hash_hex
      | "eth_getLogs" -> `List []
      | other -> Alcotest.failf "unexpected method: %s" other)
  in
  let boundary_provider =
    match Provider.create boundary_transport with
    | Ok provider -> provider
    | Error error -> Alcotest.failf "provider: %a" Wei.Error.pp error
  in
  let boundary_indexer =
    Indexer.make ~name:"max-int64-block" ~provider:boundary_provider
      ~contract:token
      ~event:(module Transfer)
      ~on_event:(fun _tx _log _event -> ())
      ~on_revert:(fun _tx _reverted -> ())
      ~finality:`Latest ~range:100 ~start_block:prev_block ()
  in
  run boundary_indexer pool;
  match Indexer.run boundary_indexer pool with
  | Error message ->
      Alcotest.(check string)
        "cursor at Int64.max_int does not wrap negative"
        "the indexer cursor reached Int64.max_int" message
  | Ok () -> Alcotest.fail "cursor past Int64.max_int must return Error"

let test_invalid_indexer_names () =
  let chain = Fake_chain.create () in
  let provider = make_provider chain in
  List.iter
    (fun bad_name ->
      match
        Indexer.make ~name:bad_name ~provider ~contract:token
          ~event:(module Transfer)
          ~on_event:(fun _tx _log _event -> ())
          ~on_revert:(fun _tx _reverted -> ())
          ()
      with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.failf "indexer name %S should have been rejected" bad_name)
    [ ".leading-dot"; "_leading-underscore"; "-leading-dash"; ":leading-colon" ]

let () =
  Alcotest.run "wei_camavel_indexer"
    [
      ( "registry",
        [
          Alcotest.test_case "lazy query registration" `Quick
            test_lazy_query_registry;
          Alcotest.test_case "invalid indexer names" `Quick
            test_invalid_indexer_names;
        ] );
      ( "indexer",
        Db_harness.dual_dialect_cases ~migrations_dir "exactly once and restart"
          (fun _dialect pool -> test_exactly_once_and_restart pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "storage rollback and retry" (fun _dialect pool ->
              test_storage_rollback_and_retry pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir "reorganization"
            (fun _dialect pool -> test_reorganization pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir "finalized default"
            (fun _dialect pool -> test_finalized_default pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "requires range end hash" (fun _dialect pool ->
              test_requires_range_end_hash pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "reorg between plan and eth_getLogs" (fun _dialect pool ->
              test_reorg_between_plan_and_get_logs pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "cancellation propagates" (fun _dialect pool ->
              test_cancellation_propagates pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir "int64 block bounds"
            (fun _dialect pool -> test_int64_block_bounds pool) );
    ]
