let check_hash expected input =
  Alcotest.(check string) input expected (Keccak.hash input |> Hash.to_hex)

let test_vectors () =
  check_hash
    "0xc5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470" "";
  check_hash
    "0x4e03657aea45a94fc7d47ba826c8d667c0d1e6e33a64a036ec44f58fa12d6c45" "abc";
  Alcotest.(check string)
    "ERC-20 selector" "a9059cbb"
    (String.sub (Keccak.hash "transfer(address,uint256)" |> Hash.to_hex) 2 8)

let test_sha3_control () =
  let sha3 = Digestif.SHA3_256.(to_raw_string (digest_string "")) in
  Alcotest.(check string)
    "SHA3-256 differs from Keccak-256"
    "0xa7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a"
    (Hex.encode sha3);
  Alcotest.(check bool)
    "Keccak and SHA3 differ" true
    (not (String.equal sha3 (Keccak.hash "" |> Hash.to_bytes)))

let test_hash_lengths () =
  (match Hash.of_bytes (String.make 31 'a') with
  | Error (Hash.Wrong_length 31) -> ()
  | _ -> Alcotest.fail "31-byte hash accepted");
  (match Hash.of_bytes (String.make 33 'a') with
  | Error (Hash.Wrong_length 33) -> ()
  | _ -> Alcotest.fail "33-byte hash accepted");
  match Hash.of_bytes (String.make 32 'a') with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "32-byte hash rejected"

let length_property =
  QCheck.Test.make ~name:"keccak output is 32 bytes" ~count:100 QCheck.string
    (fun input -> String.length (Keccak.hash input |> Hash.to_bytes) = 32)

let qcheck name test =
  Alcotest.test_case name `Quick (fun () ->
      QCheck.Test.check_exn ~rand:(Random.State.make_self_init ()) test)

let tests =
  [
    Alcotest.test_case "Keccak vectors" `Quick test_vectors;
    Alcotest.test_case "SHA3 control" `Quick test_sha3_control;
    Alcotest.test_case "hash lengths" `Quick test_hash_lengths;
    qcheck "length property" length_property;
  ]
