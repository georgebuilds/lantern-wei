let hash text =
  match Wei.Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "hash: %a" Wei.Hash.pp_error error

let address text =
  match Wei.Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "address: %a" Wei.Address.pp_error error

let zero_address = address ("0x" ^ String.make 40 '0')
let zero_hash = hash ("0x" ^ String.make 64 '0')

let log ~topics ~data =
  {
    Wei.Log.address = zero_address;
    topics;
    data;
    block_number = Z.zero;
    block_hash = zero_hash;
    transaction_hash = zero_hash;
    transaction_index = Z.zero;
    log_index = Z.zero;
    removed = false;
  }

let topic_of_signature signature = Wei.Keccak.hash signature

let indexed_topic ty value =
  match Wei.Abi.indexed_topic ty value with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "indexed topic: %a" Wei.Abi.pp_error error

let test_data_stored () =
  let key = "alpha" in
  let value = "payload" in
  let count = Wei.U256.of_int 7 |> Result.get_ok in
  let key_topic = indexed_topic Wei.Abi.string key in
  let data =
    match
      Wei.Abi.encode_args Wei.Abi.[ Wei.Abi.bytes; Wei.Abi.uint256 ] value count
    with
    | Ok data -> data
    | Error error -> Alcotest.failf "encode: %a" Wei.Abi.pp_error error
  in
  let log =
    log
      ~topics:
        [ topic_of_signature "DataStored(string,bytes,uint256)"; key_topic ]
      ~data
  in
  Printf.eprintf "data=%s\n" (Wei.Hex.encode data);
  (match Corpus.Events.Data_stored.decode log with
  | Error error ->
      Alcotest.failf "DataStored.decode: %a" Wei.Event.pp_error error
  | Ok event ->
      Alcotest.(check bool)
        "key is the indexed hash" true
        (Wei.Hash.equal event.Corpus.Events.Data_stored.key key_topic);
      Alcotest.(check string) "value" value event.value;
      Alcotest.(check string) "count" "7" (Wei.U256.to_string event.count));
  let filter = Corpus.Events.Data_stored.filter ~key:[ key_topic ] () in
  Alcotest.(check int)
    "two topic positions" 2
    (List.length filter.Wei.Log.topics);
  match filter.topics with
  | [ Wei.Log.One topic; Wei.Log.Any_of [ key ] ] ->
      Alcotest.(check bool)
        "filter topic zero" true
        (Wei.Hash.equal topic
           (topic_of_signature "DataStored(string,bytes,uint256)"));
      Alcotest.(check bool) "filter key" true (Wei.Hash.equal key key_topic)
  | _ -> Alcotest.fail "the filter topics are not the expected shape"

let test_data_stored_wrong_topic () =
  let wrong = topic_of_signature "Other(string)" in
  let log = log ~topics:[ wrong; zero_hash ] ~data:"" in
  match Corpus.Events.Data_stored.decode log with
  | Ok _ -> Alcotest.fail "the wrong topic zero should be rejected"
  | Error error -> (
      match error with
      | Wei.Event.Wrong_topic _ -> ()
      | _ -> Alcotest.fail "the error is not Wrong_topic")

let test_anonymous () =
  let key_topic = zero_hash in
  let log = log ~topics:[ key_topic ] ~data:"" in
  (match Corpus.Events.Anon.decode log with
  | Error error -> Alcotest.failf "Anon.decode: %a" Wei.Event.pp_error error
  | Ok event ->
      Alcotest.(check bool)
        "anonymous key" true
        (Wei.Hash.equal event.Corpus.Events.Anon.key key_topic));
  let filter = Corpus.Events.Anon.filter ~key:[ key_topic ] () in
  match filter.Wei.Log.topics with
  | [ Wei.Log.Any_of [ key ] ] ->
      Alcotest.(check bool)
        "anonymous filter key" true
        (Wei.Hash.equal key key_topic)
  | _ -> Alcotest.fail "the anonymous filter has no topic zero"

let custom_selector signature =
  String.sub (Wei.Hash.to_bytes (Wei.Keccak.hash signature)) 0 4

let test_error_decode () =
  let account = address "0x00000000000000000000000000000000000000aa" in
  let data =
    match Wei.Abi.encode Wei.Abi.address account with
    | Ok data -> data
    | Error error -> Alcotest.failf "encode: %a" Wei.Abi.pp_error error
  in
  (match
     Corpus.Events.decode_error
       (Wei.Error.Custom
          { selector = custom_selector "NotAllowed(address)"; data })
   with
  | Corpus.Events.Not_allowed { account = decoded } ->
      Alcotest.(check bool)
        "decoded account" true
        (Wei.Address.equal decoded account)
  | _ -> Alcotest.fail "the custom error did not decode");
  (match
     Corpus.Events.decode_error (Wei.Error.Custom { selector = "nope"; data })
   with
  | Corpus.Events.Unknown (Wei.Error.Custom _) -> ()
  | _ -> Alcotest.fail "an unknown selector should fall back to Unknown");
  (match
     Corpus.Events.decode_error
       (Wei.Error.Custom { selector = custom_selector "Empty()"; data = "" })
   with
  | Corpus.Events.Empty -> ()
  | _ -> Alcotest.fail "a zero-parameter error did not decode");
  match Corpus.Events.decode_error (Wei.Error.Reason "not allowed") with
  | Corpus.Events.Unknown (Wei.Error.Reason "not allowed") -> ()
  | _ -> Alcotest.fail "a standard revert should fall back to Unknown"

let tests =
  [
    Alcotest.test_case "data stored" `Quick test_data_stored;
    Alcotest.test_case "wrong topic" `Quick test_data_stored_wrong_topic;
    Alcotest.test_case "anonymous" `Quick test_anonymous;
    Alcotest.test_case "error decode" `Quick test_error_decode;
  ]

let () = Alcotest.run "wei_ppx_corpus" [ ("corpus", tests) ]
