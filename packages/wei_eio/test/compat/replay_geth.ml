open Wei
module Json = Yojson.Safe.Util

let fail format = Printf.ksprintf failwith format

let expect_ok = function
  | Ok value -> value
  | Error error -> fail "%s" (Format.asprintf "%a" Error.pp error)

let normalize json =
  match json with
  | `Assoc fields -> Yojson.Safe.sort (`Assoc (List.remove_assoc "id" fields))
  | _ -> fail "expected object"

let rec read_pairs input =
  match input_line input with
  | exception End_of_file -> []
  | line -> (
      match String.split_on_char '\t' line with
      | [ request; response ] ->
          (Yojson.Safe.from_string request, Yojson.Safe.from_string response)
          :: read_pairs input
      | [ head ] when String.starts_with ~prefix:"canonical " head ->
          read_pairs input
      | _ -> fail "malformed Geth transcript line")

let replay pairs =
  let remaining = ref pairs in
  let transport =
    Wei_eio.Transport.of_fun ~name:"geth-transcript" (fun body ->
        let request = Yojson.Safe.from_string body in
        match !remaining with
        | (expected, `Assoc response) :: rest
          when normalize expected = normalize request ->
            remaining := rest;
            let id = Json.member "id" request in
            Ok
              (Yojson.Safe.to_string
                 (`Assoc (("id", id) :: List.remove_assoc "id" response)))
        | _ -> fail "request diverged from Geth transcript: %s" body)
  in
  let module P = Wei_eio.Provider in
  let provider = expect_ok (P.create ~chain_id:(Z.of_int 1337) transport) in
  let run method_ response block query encode =
    match P.request_state provider ~block query with
    | Ok actual ->
        let expected = Json.member "result" response |> Json.to_string in
        if encode actual <> expected then fail "%s expected %s" method_ expected
    | Error (Error.Rpc { code; message; data = None }) ->
        let expected = Json.member "error" response in
        if
          (code <> Json.(member "code" expected |> to_int))
          || message <> Json.(member "message" expected |> to_string)
        then fail "%s error differs from Geth" method_
    | Error error -> fail "%s: %s" method_ (Format.asprintf "%a" Error.pp error)
  in
  let prefixed_address json =
    Json.to_string json |> Address.of_string |> Result.get_ok
  in
  let check (request, response) =
    let method_ = Json.(member "method" request |> to_string) in
    match (method_, Json.(member "params" request |> to_list)) with
    | "eth_getBlockByNumber", [ `String "0x1"; `Bool false ] ->
        ignore
          (expect_ok
             (P.request provider
                (Rpc.Block_by_number { number = Block.Number Z.one })))
    | method_, args -> (
        let args, pin =
          match List.rev args with
          | pin :: reversed -> (List.rev reversed, pin)
          | [] -> fail "%s has no pin" method_
        in
        let hash =
          Json.(member "blockHash" pin |> to_string)
          |> Hash.of_hex |> Result.get_ok
        in
        let require_canonical =
          Json.(member "requireCanonical" pin |> to_option to_bool)
        in
        let block = Rpc.State_block.by_hash ?require_canonical hash in
        let run query encode = run method_ response block query encode in
        match (method_, args) with
        | "eth_call", [ call ] ->
            let to_ = prefixed_address (Json.member "to" call) in
            run (Rpc.Read_call (Rpc.Call.make ~to_ ~data:"" ())) Hex.encode
        | "eth_getBalance", [ address ] ->
            run (Rpc.Read_balance (prefixed_address address)) U256.to_hex
        | "eth_getTransactionCount", [ address ] ->
            run (Rpc.Read_nonce (prefixed_address address)) Hex.encode_quantity
        | "eth_getCode", [ address ] ->
            run (Rpc.Read_code (prefixed_address address)) Hex.encode
        | "eth_getStorageAt", [ address; `String slot ] ->
            let slot = Result.get_ok (U256.of_string slot) in
            run
              (Rpc.Read_storage { address = prefixed_address address; slot })
              (fun word -> Hex.encode (U256.to_be_bytes word))
        | _ ->
            fail "unexpected Geth transcript method or parameters: %s" method_)
  in
  let requests = !remaining in
  List.iter check requests;
  if !remaining <> [] then fail "Geth transcript was not fully consumed";
  Printf.printf
    "Replayed %d state reads plus chain-id and canonical block lookup through \
     installed Wei\n"
    (List.length requests - 1)

let () = replay (In_channel.with_open_text Sys.argv.(1) read_pairs)
