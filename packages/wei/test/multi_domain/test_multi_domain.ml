(* No call into the binding may happen before the domains pass the barrier.
   The eager context is created during library initialization, which happens
   before [worker] runs. Against the old [Lazy.force] implementation, all four
   domains race the first force and most of them raise
   [CamlinternalLazy.Undefined]. *)

let domains = 4
let rounds = 100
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
    for round = 1 to rounds do
      (* One domain swaps randomized contexts while the others sign. The swap
         must not disturb a context that is already in use. *)
      (if index = 0 && round mod 2 = 0 then
         let seed =
           String.init 32 (fun byte -> Char.chr ((byte + round) land 0xff))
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
