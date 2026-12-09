let body = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"eth_chainId\"}"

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
        | Ok _ -> Alcotest.fail "a 503 should fail")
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
  Alcotest.run "wei_eio_http"
    [
      ( "http",
        [
          Alcotest.test_case "success" `Quick test_http_success;
          Alcotest.test_case "status" `Quick test_http_status;
          Alcotest.test_case "oversized" `Quick test_http_oversized;
          Alcotest.test_case "limit boundary" `Quick test_http_limit_boundary;
          Alcotest.test_case "timeout" `Quick test_http_timeout;
        ] );
    ]
