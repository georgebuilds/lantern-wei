let failure reason = Error reason

let mock ~name log behaviour =
  Wei_eio.Transport.of_fun ~name (fun body ->
      log := (name, body) :: !log;
      behaviour body)

let body = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"eth_chainId\"}"

let test_of_fun () =
  let log = ref [] in
  let transport = mock ~name:"primary" log (fun _ -> Ok "response") in
  (match Wei_eio.Transport.send transport body with
  | Ok response -> Alcotest.(check string) "response" "response" response
  | Error error ->
      Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error);
  Alcotest.(check int) "calls" 1 (List.length !log)

let test_fallback_order () =
  let log = ref [] in
  let primary =
    mock ~name:"primary" log (fun _ -> failure (Wei.Error.Connection "refused"))
  in
  let secondary = mock ~name:"secondary" log (fun _ -> Ok "from-secondary") in
  let transport = Wei_eio.Transport.fallback [ primary; secondary ] in
  (match Wei_eio.Transport.send transport body with
  | Ok response -> Alcotest.(check string) "response" "from-secondary" response
  | Error error ->
      Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error);
  Alcotest.(check (list string))
    "order" [ "primary"; "secondary" ]
    (List.map fst (List.rev !log));
  log := [];
  (match Wei_eio.Transport.send transport body with
  | Ok _ -> ()
  | Error error ->
      Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error);
  Alcotest.(check (list string))
    "ranked order" [ "secondary" ]
    (List.map fst (List.rev !log))

let test_fallback_empty () =
  let transport = Wei_eio.Transport.fallback [] in
  match Wei_eio.Transport.send transport body with
  | Error { Wei.Error.reason = Wei.Error.No_endpoints; _ } -> ()
  | Error error ->
      Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
  | Ok _ -> Alcotest.fail "an empty fallback should fail"

let test_fallback_all_fail () =
  let log = ref [] in
  let first = mock ~name:"first" log (fun _ -> failure Wei.Error.Timeout) in
  let second =
    mock ~name:"second" log (fun _ ->
        failure (Wei.Error.Http_status { status = 503; retry_after_s = None }))
  in
  let transport = Wei_eio.Transport.fallback [ first; second ] in
  match Wei_eio.Transport.send transport body with
  | Error { Wei.Error.endpoint = "second"; _ } -> ()
  | Error error ->
      Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
  | Ok _ -> Alcotest.fail "all transports should fail"

let test_retry_success () =
  Eio_mock.Backend.run_full (fun env ->
      let attempts = ref 0 in
      let transport =
        Wei_eio.Transport.of_fun ~name:"retry" (fun _ ->
            incr attempts;
            if !attempts < 3 then failure Wei.Error.Timeout else Ok "done")
      in
      let retried =
        Wei_eio.Transport.retry ~clock:env#clock
          ~policy:Wei_eio.Transport.default_policy transport
      in
      match Wei_eio.Transport.send retried body with
      | Ok response ->
          Alcotest.(check string) "response" "done" response;
          Alcotest.(check int) "attempts" 3 !attempts;
          Alcotest.(check bool) "waited" true (Eio.Time.now env#clock > 0.)
      | Error error ->
          Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error)

let test_retry_not_retryable () =
  Eio_mock.Backend.run_full (fun env ->
      let attempts = ref 0 in
      let transport =
        Wei_eio.Transport.of_fun ~name:"retry" (fun _ ->
            incr attempts;
            failure
              (Wei.Error.Http_status { status = 400; retry_after_s = None }))
      in
      let retried =
        Wei_eio.Transport.retry ~clock:env#clock
          ~policy:Wei_eio.Transport.default_policy transport
      in
      match Wei_eio.Transport.send retried body with
      | Error
          { Wei.Error.reason = Wei.Error.Http_status { status = 400; _ }; _ } ->
          Alcotest.(check int) "attempts" 1 !attempts
      | Error error ->
          Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
      | Ok _ -> Alcotest.fail "a 400 should fail")

let test_retry_after () =
  Eio_mock.Backend.run_full (fun env ->
      let attempts = ref 0 in
      let transport =
        Wei_eio.Transport.of_fun ~name:"retry" (fun _ ->
            incr attempts;
            if !attempts = 1 then
              failure
                (Wei.Error.Http_status
                   { status = 429; retry_after_s = Some 2.0 })
            else Ok "done")
      in
      let retried =
        Wei_eio.Transport.retry ~clock:env#clock
          ~policy:Wei_eio.Transport.default_policy transport
      in
      match Wei_eio.Transport.send retried body with
      | Ok _ ->
          Alcotest.(check int) "attempts" 2 !attempts;
          Alcotest.(check bool)
            "respected Retry-After" true
            (Eio.Time.now env#clock >= 2.0)
      | Error error ->
          Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error)

let test_retry_exhausted () =
  Eio_mock.Backend.run_full (fun env ->
      let attempts = ref 0 in
      let transport =
        Wei_eio.Transport.of_fun ~name:"retry" (fun _ ->
            incr attempts;
            failure Wei.Error.Timeout)
      in
      let policy = { Wei_eio.Transport.default_policy with max_attempts = 2 } in
      let retried =
        Wei_eio.Transport.retry ~clock:env#clock ~policy transport
      in
      match Wei_eio.Transport.send retried body with
      | Error { Wei.Error.reason = Wei.Error.Timeout; _ } ->
          Alcotest.(check int) "attempts" 2 !attempts
      | Error error ->
          Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error
      | Ok _ -> Alcotest.fail "the retry should be exhausted")

let test_retry_invalid_policy () =
  Eio_mock.Backend.run_full (fun env ->
      let transport = Wei_eio.Transport.of_fun ~name:"retry" (fun _ -> Ok "") in
      let policy = { Wei_eio.Transport.default_policy with max_attempts = 0 } in
      match Wei_eio.Transport.retry ~clock:env#clock ~policy transport with
      | _ -> Alcotest.fail "an invalid policy should raise"
      | exception Invalid_argument _ -> ())

let test_retry_after_bounds () =
  let run_once ?max_retry_after_s ~hint () =
    let elapsed = ref 0. in
    Eio_mock.Backend.run_full (fun env ->
        let attempts = ref 0 in
        let transport =
          Wei_eio.Transport.of_fun ~name:"retry-bound" (fun _ ->
              incr attempts;
              if !attempts = 1 then
                failure
                  (Wei.Error.Http_status { status = 429; retry_after_s = hint })
              else Ok "done")
        in
        let retried =
          Wei_eio.Transport.retry ~clock:env#clock ?max_retry_after_s
            ~policy:Wei_eio.Transport.default_policy transport
        in
        match Wei_eio.Transport.send retried body with
        | Ok _ -> elapsed := Eio.Time.now env#clock
        | Error error ->
            Alcotest.failf "unexpected error: %a" Wei.Error.pp_transport error);
    !elapsed
  in
  let inf_wait = run_once ~hint:(Some Float.infinity) () in
  Alcotest.(check bool)
    "infinite Retry-After falls back to normal backoff" true (inf_wait < 1.0);
  let nan_wait = run_once ~hint:(Some Float.nan) () in
  Alcotest.(check bool)
    "NaN Retry-After falls back to normal backoff" true (nan_wait < 1.0);
  let default_capped = run_once ~hint:(Some 1_000_000.0) () in
  Alcotest.(check bool)
    "huge Retry-After capped at default_max_retry_after_s" true
    (default_capped >= Wei_eio.Transport.default_max_retry_after_s
    && default_capped <= Wei_eio.Transport.default_max_retry_after_s +. 0.1);
  let custom_capped =
    run_once ~max_retry_after_s:3.5 ~hint:(Some 1_000_000.0) ()
  in
  Alcotest.(check bool)
    "huge Retry-After capped at configured max_retry_after_s" true
    (custom_capped >= 3.5 && custom_capped <= 3.6);
  let finite_above_max_delay =
    run_once ~max_retry_after_s:10.0 ~hint:(Some 4.5) ()
  in
  Alcotest.(check bool)
    "finite Retry-After above max_delay_s honored within policy cap" true
    (finite_above_max_delay >= 4.5 && finite_above_max_delay <= 4.6);
  Eio_mock.Backend.run_full (fun env ->
      let transport = Wei_eio.Transport.of_fun ~name:"retry" (fun _ -> Ok "") in
      (match
         Wei_eio.Transport.retry ~clock:env#clock ~max_retry_after_s:Float.nan
           transport
       with
      | _ -> Alcotest.fail "NaN max_retry_after_s should raise"
      | exception Invalid_argument _ -> ());
      let nan_policy =
        { Wei_eio.Transport.default_policy with max_delay_s = Float.infinity }
      in
      match
        Wei_eio.Transport.retry ~clock:env#clock ~policy:nan_policy transport
      with
      | _ -> Alcotest.fail "non-finite policy delay should raise"
      | exception Invalid_argument _ -> ())

let test_error_retryable () =
  Alcotest.(check bool)
    "timeout" true
    (Wei.Error.is_retryable
       (Wei.Error.Transport { endpoint = "x"; reason = Wei.Error.Timeout }));
  Alcotest.(check bool)
    "400" false
    (Wei.Error.is_retryable
       (Wei.Error.Transport
          {
            endpoint = "x";
            reason =
              Wei.Error.Http_status { status = 400; retry_after_s = None };
          }));
  Alcotest.(check bool)
    "429" true
    (Wei.Error.is_retryable
       (Wei.Error.Transport
          {
            endpoint = "x";
            reason =
              Wei.Error.Http_status { status = 429; retry_after_s = None };
          }));
  Alcotest.(check bool)
    "rate limit rpc" true
    (Wei.Error.is_retryable
       (Wei.Error.Rpc { code = -32005; message = "limit"; data = None }))

let test_fallback_multi_demote () =
  let calls = ref [] in
  let fail name =
    Wei_eio.Transport.of_fun ~name (fun _ ->
        calls := name :: !calls;
        Error Wei.Error.Timeout)
  in
  let succeed name =
    Wei_eio.Transport.of_fun ~name (fun _ ->
        calls := name :: !calls;
        Ok "ok")
  in
  let fallback =
    Wei_eio.Transport.fallback [ fail "a"; fail "b"; succeed "c" ]
  in
  Alcotest.(check (result string string))
    "first call reaches c" (Ok "ok")
    (Wei_eio.Transport.send fallback "1" |> Result.map_error (fun _ -> "err"));
  Alcotest.(check (list string))
    "first call order" [ "a"; "b"; "c" ] (List.rev !calls);
  calls := [];
  Alcotest.(check (result string string))
    "second call hits c first" (Ok "ok")
    (Wei_eio.Transport.send fallback "2" |> Result.map_error (fun _ -> "err"));
  Alcotest.(check (list string))
    "both a and b remain demoted behind c" [ "c" ] (List.rev !calls)

let tests =
  [
    Alcotest.test_case "of_fun" `Quick test_of_fun;
    Alcotest.test_case "fallback order" `Quick test_fallback_order;
    Alcotest.test_case "fallback multi-failure demotion" `Quick
      test_fallback_multi_demote;
    Alcotest.test_case "fallback empty" `Quick test_fallback_empty;
    Alcotest.test_case "fallback all fail" `Quick test_fallback_all_fail;
    Alcotest.test_case "retry success" `Quick test_retry_success;
    Alcotest.test_case "retry not retryable" `Quick test_retry_not_retryable;
    Alcotest.test_case "retry after" `Quick test_retry_after;
    Alcotest.test_case "retry exhausted" `Quick test_retry_exhausted;
    Alcotest.test_case "retry invalid policy" `Quick test_retry_invalid_policy;
    Alcotest.test_case "retry after bounds" `Quick test_retry_after_bounds;
    Alcotest.test_case "error retryable" `Quick test_error_retryable;
  ]

let () = Alcotest.run "wei_eio" [ ("transport", tests) ]
