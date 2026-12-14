let body = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"eth_chainId\"}"

let contains text needle =
  let needle_length = String.length needle in
  let rec loop index =
    if index + needle_length > String.length text then false
    else if String.equal (String.sub text index needle_length) needle then true
    else loop (index + 1)
  in
  needle_length = 0 || loop 0

let with_server ~net ~callback action =
  Eio.Switch.run @@ fun sw ->
  let listener =
    Eio.Net.listen ~sw ~backlog:5 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | _ -> Alcotest.fail "the test listener is not TCP"
  in
  let server = Cohttp_eio.Server.make ~callback () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Cohttp_eio.Server.run ~on_error:(fun _ -> ()) listener server);
  action ("http://127.0.0.1:" ^ string_of_int port ^ "/rpc")

let respond_string ?headers ~status body =
  Cohttp_eio.Server.respond_string ?headers ~status ~body ()

let () =
  Eio_main.run @@ fun env ->
  let net = env#net and clock = env#clock in
  let test_http_success () =
    with_server ~net
      ~callback:(fun _conn _request _body ->
        respond_string ~status:`OK
          "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":\"0x1\"}")
      (fun url ->
        let transport =
          Wei_eio.Transport.http ~net ~clock (Uri.of_string url)
        in
        match Wei_eio.Transport.send transport body with
        | Ok response ->
            Alcotest.(check string)
              "response" "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":\"0x1\"}"
              response
        | Error error ->
            Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error)
  in
  let test_http_status () =
    with_server ~net
      ~callback:(fun _conn _request _body ->
        respond_string
          ~headers:(Http.Header.of_list [ ("retry-after", "1") ])
          ~status:`Service_unavailable "unavailable")
      (fun url ->
        let transport =
          Wei_eio.Transport.http ~net ~clock (Uri.of_string url)
        in
        match Wei_eio.Transport.send transport body with
        | Error
            {
              Wei.Error.reason =
                Wei.Error.Http_status { status = 503; retry_after_s = Some 1.0 };
              _;
            } ->
            ()
        | Error error ->
            Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
        | Ok _ -> Alcotest.fail "a 503 should fail");
    List.iter
      (fun bad_header ->
        with_server ~net
          ~callback:(fun _conn _request _body ->
            respond_string
              ~headers:(Http.Header.of_list [ ("retry-after", bad_header) ])
              ~status:`Service_unavailable "unavailable")
          (fun url ->
            let transport =
              Wei_eio.Transport.http ~net ~clock (Uri.of_string url)
            in
            match Wei_eio.Transport.send transport body with
            | Error
                {
                  Wei.Error.reason =
                    Wei.Error.Http_status { status = 503; retry_after_s = None };
                  _;
                } ->
                ()
            | Error error ->
                Alcotest.failf "header %S was not rejected: %a" bad_header
                  Wei.Error.pp_transport error
            | Ok _ -> Alcotest.fail "a 503 should fail"))
      [ "inf"; "NaN"; "-5"; "1e400" ]
  in
  let test_http_oversized () =
    with_server ~net
      ~callback:(fun _conn _request _body ->
        respond_string ~status:`OK (String.make 1000 'x'))
      (fun url ->
        let transport =
          Wei_eio.Transport.http ~net ~clock ~max_response_bytes:100
            (Uri.of_string url)
        in
        match Wei_eio.Transport.send transport body with
        | Error
            {
              Wei.Error.reason = Wei.Error.Oversized_response { limit = 100 };
              _;
            } ->
            ()
        | Error error ->
            Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
        | Ok _ -> Alcotest.fail "an oversized response should fail")
  in
  let test_http_limit_boundary () =
    let check body limit accepted =
      with_server ~net
        ~callback:(fun _conn _request _body -> respond_string ~status:`OK body)
        (fun url ->
          let transport =
            Wei_eio.Transport.http ~net ~clock ~max_response_bytes:limit
              (Uri.of_string url)
          in
          match Wei_eio.Transport.send transport body with
          | Ok response ->
              if not accepted then
                Alcotest.fail "a body over the limit was accepted";
              Alcotest.(check string) "body" body response
          | Error
              {
                Wei.Error.reason = Wei.Error.Oversized_response { limit = got };
                _;
              } ->
              Alcotest.(check int) "limit" limit got;
              if accepted then Alcotest.fail "a body at the limit was rejected"
          | Error error ->
              Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error)
    in
    check (String.make 100 'x') 100 true;
    check (String.make 101 'x') 100 false
  in
  let test_http_timeout () =
    with_server ~net
      ~callback:(fun _conn _request _body ->
        Eio.Time.sleep clock 0.05;
        respond_string ~status:`OK "late")
      (fun url ->
        let transport =
          Wei_eio.Transport.http ~net ~clock ~timeout_s:0.01 (Uri.of_string url)
        in
        match Wei_eio.Transport.send transport body with
        | Error { Wei.Error.reason = Wei.Error.Timeout; _ } -> ()
        | Error error ->
            Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
        | Ok _ -> Alcotest.fail "a slow response should time out")
  in
  let test_http_ip_literal () =
    let check uri host =
      match Wei_eio.Transport.http ~net ~clock (Uri.of_string uri) with
      | exception Invalid_argument message ->
          Alcotest.(check bool)
            (uri ^ " names the endpoint")
            true (contains message host)
      | _ -> Alcotest.failf "%s was accepted" uri
    in
    check "https://192.0.2.1/rpc" "192.0.2.1";
    check "https://[2001:db8::1]:8545/rpc" "2001:db8::1";
    check "https://127.0.0.1./rpc" "127.0.0.1";
    check "https://2130706433/rpc" "2130706433";
    check "https://rpc_node.internal/rpc" "rpc_node.internal";
    let hostname =
      Wei_eio.Transport.http ~net ~clock
        (Uri.of_string "https://example.com/rpc")
    in
    Alcotest.(check string)
      "hostname endpoint" "example.com"
      (Wei_eio.Transport.name hostname)
  in
  let test_state_http_boundary () =
    let module T = Wei_eio.Transport in
    let module P = Wei_eio.Provider in
    let block = Rpc.State_block.by_hash ~require_canonical:true Hash.zero in
    let query = Rpc.Read_balance Address.zero in
    let expected =
      Rpc.encode_state ~id:1 ~block query |> Yojson.Safe.to_string
    in
    let chain_envelope =
      Rpc.encode ~id:1 Rpc.Chain_id |> Yojson.Safe.to_string
    in
    let rejection =
      {|{"jsonrpc":"2.0","id":1,"error":{"code":-32000,"message":"not canonical","data":"0x0001"}}|}
    in
    let check status response fallback =
      let seen = ref [] in
      let callback leaf ~status response _conn _request body =
        let request = Eio.Buf_read.(take_all (of_flow ~max_size:4096 body)) in
        if request = chain_envelope then
          respond_string ~status:`OK {|{"jsonrpc":"2.0","id":1,"result":"0x1"}|}
        else (
          seen := (leaf, request) :: !seen;
          respond_string ~status response)
      in
      with_server ~net ~callback:(callback "primary" ~status response)
        (fun primary_url ->
          with_server ~net
            ~callback:
              (callback "secondary" ~status:`OK
                 {|{"jsonrpc":"2.0","id":1,"result":"0x2"}|})
            (fun secondary_url ->
              let http url =
                T.http ~net ~clock ~max_response_bytes:150 (Uri.of_string url)
              in
              let provider =
                match
                  P.create (T.fallback [ http primary_url; http secondary_url ])
                with
                | Ok provider -> provider
                | Error error -> Alcotest.failf "startup: %a" Error.pp error
              in
              Alcotest.(check int)
                "state sends before request" 0 (List.length !seen);
              (match P.request_state provider ~block query with
              | Ok value when fallback ->
                  Alcotest.(check string)
                    "secondary balance" "0x2" (U256.to_hex value)
              | Error
                  (Error.Rpc
                     {
                       code = -32000;
                       message = "not canonical";
                       data = Some "0x0001";
                     })
                when not fallback ->
                  ()
              | Error error ->
                  Alcotest.failf "unexpected upstream error: %a" Error.pp error
              | Ok _ -> Alcotest.fail "the semantic rejection was swallowed");
              let calls = List.rev !seen in
              Alcotest.(check (list string))
                "HTTP calls after startup"
                (if fallback then [ "primary"; "secondary" ] else [ "primary" ])
                (List.map fst calls);
              List.iter
                (fun (_, request) ->
                  Alcotest.(check string) "same pinned request" expected request)
                calls))
    in
    check `OK rejection false;
    check `Service_unavailable rejection true;
    check `OK (rejection ^ String.make 151 ' ') true
  in
  Alcotest.run "wei_eio_http"
    [
      ( "http",
        [
          Alcotest.test_case "success" `Quick test_http_success;
          Alcotest.test_case "state HTTP fallback boundary" `Quick
            test_state_http_boundary;
          Alcotest.test_case "status" `Quick test_http_status;
          Alcotest.test_case "oversized" `Quick test_http_oversized;
          Alcotest.test_case "limit boundary" `Quick test_http_limit_boundary;
          Alcotest.test_case "timeout" `Quick test_http_timeout;
          Alcotest.test_case "ip literal" `Quick test_http_ip_literal;
        ] );
    ]
