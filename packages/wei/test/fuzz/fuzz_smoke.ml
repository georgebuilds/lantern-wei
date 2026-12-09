(* A bounded smoke run of every public decoder in the normal test suite. The
   nightly workflow runs the same harness with a one-hour budget. *)

let () =
  let seed =
    match Sys.getenv_opt "WEI_FUZZ_SMOKE_SEED" with
    | Some text -> int_of_string (String.trim text)
    | None -> 1
  in
  Fuzz_lib.run ~seed ~seconds:1.0
