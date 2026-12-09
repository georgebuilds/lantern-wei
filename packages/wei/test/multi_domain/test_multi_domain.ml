(* The secp256k1 context is created eagerly when [Wei] is initialized, before
   the domains below are spawned. This executable exists so that the domain
   test is not sharing a warmed context with the main test suite. *)

let domains = 4
let rounds = 100
let ready = Atomic.make 0
let failures = Atomic.make 0

let secret_key =
  Wei.Signature.secret_key_of_hex
    "0x0000000000000000000000000000000000000000000000000000000000000001"
  |> Result.get_ok

let public_key = Wei.Signature.public_key secret_key
let expected_address = Wei.Signature.address secret_key
let digest = Wei.Keccak.hash "lantern wei multi-domain test"

let check () =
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

let worker () =
  Atomic.incr ready;
  while Atomic.get ready < domains do
    Domain.cpu_relax ()
  done;
  for _ = 1 to rounds do
    check ()
  done

let () =
  List.init domains (fun _ -> Domain.spawn worker) |> List.iter Domain.join;
  let failures = Atomic.get failures in
  if failures <> 0 then (
    Printf.eprintf "multi-domain signature failures: %d\n" failures;
    exit 1)
