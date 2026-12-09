(* Each domain owns its libsecp256k1 context. No call into the binding may
   happen before the domains pass the barrier, so every worker also exercises
   lazy per-domain context creation from several domains at once. The test
   checks that signing, verification, and recovery stay correct while one
   domain repeatedly randomizes its own context. *)

let domains = 6
let rounds = 250
let ready = Atomic.make 0
let failures = Atomic.make 0

let worker index =
  Atomic.incr ready;
  while Atomic.get ready < domains do
    Domain.cpu_relax ()
  done;
  try
    let secret_key =
      Wei.Signature.secret_key_of_hex
        "0x0000000000000000000000000000000000000000000000000000000000000001"
      |> Result.get_ok
    in
    let digest = Wei.Keccak.hash "lantern wei multi-domain test" in
    let public_key = Wei.Signature.public_key secret_key in
    let expected_address = Wei.Signature.address secret_key in
    (* One domain seeds its context before the first binding call, exercising
       Domain.DLS.set without an initializer. *)
    if index = 1 then
      match Wei.Signature.randomize ~seed:(String.make 32 (Char.chr 0x42)) with
      | Ok () -> ()
      | Error _ ->
          Atomic.incr failures;
          for round = 1 to rounds do
            (* The first domain replaces its own context while every domain signs.
         Other domains keep their contexts, and the swap must not disturb a
         signature in progress. *)
            (if index = 0 && round mod 10 = 0 then
               let seed =
                 String.init 32 (fun byte ->
                     Char.chr ((byte + round) land 0xff))
               in
               match Wei.Signature.randomize ~seed with
               | Ok () -> ()
               | Error _ -> Atomic.incr failures);
            let signature = Wei.Signature.sign secret_key digest in
            if not (Wei.Signature.verify public_key digest signature) then
              Atomic.incr failures;
            match Wei.Signature.recover digest signature with
            | Ok recovered
              when Wei.Address.equal
                     (Wei.Signature.address_of_public_key recovered)
                     expected_address ->
                ()
            | Ok _ | Error _ -> Atomic.incr failures
          done
  with exception_ ->
    Printf.eprintf "multi-domain worker failed: %s\n%!"
      (Printexc.to_string exception_);
    Atomic.incr failures

let () =
  List.init domains (fun index -> Domain.spawn (fun () -> worker index))
  |> List.iter Domain.join;
  let failures = Atomic.get failures in
  if failures <> 0 then (
    Printf.eprintf "multi-domain signature failures: %d\n" failures;
    exit 1)
