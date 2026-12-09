(* Shared plumbing for the QCheck properties.

   Every property prints the seed that drives its generator. Setting
   [WEI_QCHECK_SEED] replays that seed. The seed is printed before the
   property runs, so a failing CI log always contains the value needed to
   reproduce the failure locally. *)

let seed_from_environment () =
  match Sys.getenv_opt "WEI_QCHECK_SEED" with
  | None -> None
  | Some text -> (
      match int_of_string_opt (String.trim text) with
      | Some seed when seed >= 0 -> Some seed
      | _ ->
          invalid_arg "WEI_QCHECK_SEED must be a non-negative decimal integer")

let fresh_seed () =
  match seed_from_environment () with
  | Some seed -> seed
  | None ->
      let state = Random.State.make_self_init () in
      Random.State.int state 0x3fffffff

let describe_failure name seed =
  Printf.sprintf "%s (qcheck seed %d; replay with WEI_QCHECK_SEED=%d)" name seed
    seed

let run name test =
  Alcotest.test_case name `Quick (fun () ->
      let seed = fresh_seed () in
      Printf.eprintf "qcheck: %s seed=%d (override with WEI_QCHECK_SEED)\n%!"
        name seed;
      let random = Random.State.make [| seed |] in
      match QCheck.Test.check_exn ~rand:random test with
      | () -> ()
      | exception QCheck.Test.Test_fail (failed, examples) ->
          Alcotest.failf "%s on %s"
            (describe_failure failed seed)
            (String.concat "; " examples)
      | exception QCheck.Test.Test_error (failed, example, error, backtrace) ->
          Alcotest.failf "%s errored on %s: %s\n%s"
            (describe_failure failed seed)
            example (Printexc.to_string error) backtrace)
