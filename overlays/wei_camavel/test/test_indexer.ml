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

let () =
  Alcotest.run "wei_camavel_indexer"
    [
      ( "indexer",
        Db_harness.dual_dialect_cases ~migrations_dir "exactly once and restart"
          (fun _dialect pool -> test_exactly_once_and_restart pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir "reorganization"
            (fun _dialect pool -> test_reorganization pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir "finalized default"
            (fun _dialect pool -> test_finalized_default pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "requires range end hash" (fun _dialect pool ->
              test_requires_range_end_hash pool)
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "reorg between plan and eth_getLogs" (fun _dialect pool ->
              test_reorg_between_plan_and_get_logs pool) );
    ]
