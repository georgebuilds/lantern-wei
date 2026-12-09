open Wei

let address text =
  match Address.of_string text with
  | Ok address -> address
  | Error error -> Alcotest.failf "invalid address: %a" Address.pp_error error

let hash text =
  match Hash.of_hex text with
  | Ok hash -> hash
  | Error error -> Alcotest.failf "invalid hash: %a" Hash.pp_error error

let request_field body name =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let request_id body =
  match request_field body "id" with Some id -> id | None -> `Null

let request_method body =
  match request_field body "method" with
  | Some (`String method_) -> method_
  | _ -> Alcotest.fail "the mock received a request without a method"

let request_params body =
  match request_field body "params" with
  | Some (`List params) -> params
  | _ -> []

let result body value =
  `Assoc
    [ ("jsonrpc", `String "2.0"); ("id", request_id body); ("result", value) ]
  |> Yojson.Safe.to_string

let error body code message data =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", request_id body);
      ( "error",
        `Assoc
          [
            ("code", `Int code);
            ("message", `String message);
            ("data", `String data);
          ] );
    ]
  |> Yojson.Safe.to_string

let mock handler =
  Wei_eio.Transport.of_fun ~name:"mock" (fun body ->
      if String.equal (request_method body) "eth_chainId" then
        Ok (result body (`String "0x1"))
      else Ok (handler body))

let contract = address "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed"
let digest = hash ("0x" ^ String.make 64 'a')
let signature = String.make 65 '\001'

let expected_call =
  match
    Abi.encode_call ~selector:"0x1626ba7e"
      Abi.[ Fixed_bytes 32; Bytes ]
      (Hash.to_bytes digest) signature
  with
  | Ok data -> data
  | Error error -> Alcotest.failf "encode: %a" Abi.pp_error error

let call_data body =
  match request_params body with
  | `Assoc fields :: _ -> (
      match List.assoc_opt "data" fields with
      | Some (`String data) -> data
      | _ -> Alcotest.fail "the call has no data")
  | _ -> Alcotest.fail "the call has no parameters"

let test_magic_value () =
  let seen = ref None in
  let transport =
    mock (fun body ->
        seen := Some (call_data body);
        result body (`String ("0x1626ba7e" ^ String.make 56 '0')))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider ->
      (match
         Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
       with
      | Ok true -> ()
      | Ok false -> Alcotest.fail "the magic value should be accepted"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error);
      Alcotest.(check (option string))
        "calldata"
        (Some (Hex.encode expected_call))
        !seen

let test_other_value () =
  let transport =
    mock (fun body -> result body (`String ("0x" ^ String.make 64 '0')))
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true -> Alcotest.fail "a zero return value must be rejected"
      | Error error -> Alcotest.failf "verify: %a" Error.pp error)

let test_revert_is_false () =
  let transport = mock (fun body -> error body 3 "execution reverted" "0x") in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok false -> ()
      | Ok true -> Alcotest.fail "a revert must be false"
      | Error error ->
          Alcotest.failf "a revert must not be a transport error: %a" Error.pp
            error)

let test_transport_error () =
  let transport =
    Wei_eio.Transport.of_fun ~name:"mock" (fun body ->
        if String.equal (request_method body) "eth_chainId" then
          Ok (result body (`String "0x1"))
        else Error Wei.Error.Timeout)
  in
  match Wei_eio.Provider.create transport with
  | Error error -> Alcotest.failf "provider: %a" Error.pp error
  | Ok provider -> (
      match
        Wei_eio.Eip1271.verify provider ~address:contract ~digest ~signature
      with
      | Ok _ -> Alcotest.fail "a transport error must propagate"
      | Error error -> (
          match error with
          | Error.Transport _ -> ()
          | _ -> Alcotest.failf "unexpected error: %a" Error.pp error))

let () =
  Alcotest.run "wei_eio_signature"
    [
      ( "eip1271",
        [
          Alcotest.test_case "magic value" `Quick test_magic_value;
          Alcotest.test_case "other return value" `Quick test_other_value;
          Alcotest.test_case "revert is false" `Quick test_revert_is_false;
          Alcotest.test_case "transport error" `Quick test_transport_error;
        ] );
    ]
