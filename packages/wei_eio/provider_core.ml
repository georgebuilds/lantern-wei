open Wei
module Error = Wei.Error

type t = { transport : Transport.t; next_id : int Atomic.t; chain_id : Z.t }

let duplicate_submission_hash ~raw ~code message =
  let message = String.lowercase_ascii (String.trim message) in
  let legacy_prefix = "known transaction: " in
  match (code, message) with
  | -32000, ("already known" | "alreadyknown" | "known transaction")
  | -32010, "alreadyknown"
  | 1000, "already known transaction" ->
      Some (Keccak.hash raw)
  | -32000, message when String.starts_with ~prefix:legacy_prefix message ->
      (* Older Geth includes the full transaction hash without a 0x prefix. *)
      let hash = Keccak.hash raw in
      let hex = Hash.to_hex hash in
      let digits = String.sub hex 2 (String.length hex - 2) in
      if message = legacy_prefix ^ digits || message = legacy_prefix ^ hex then
        Some hash
      else None
  | _ -> None

let send transport envelope decode_response =
  let envelope = Yojson.Safe.to_string envelope in
  match Transport.send transport envelope with
  | Error transport_error -> Error (Error.Transport transport_error)
  | Ok body -> (
      match Yojson.Safe.from_string body with
      | exception Yojson.Json_error message ->
          Error
            (Error.Transport
               {
                 endpoint = Transport.name transport;
                 reason = Malformed_response message;
               })
      | json -> decode_response json)

let send_request : type a.
    Transport.t -> int -> a Rpc.request -> (a, Error.t) result =
 fun transport id request ->
  send transport (Rpc.encode ~id request) (fun json : (a, Error.t) result ->
      let result = Rpc.decode_response ~id request json in
      match (request, result) with
      | Rpc.Send_raw_transaction raw, Error (Error.Rpc { code; message; _ })
        -> (
          match duplicate_submission_hash ~raw ~code message with
          | Some hash -> Ok hash
          | None -> result)
      | _ -> result)

let next_id provider = Atomic.fetch_and_add provider.next_id 1

let request provider request =
  send_request provider.transport (next_id provider) request

let request_state provider ~block query =
  let id = next_id provider in
  send provider.transport
    (Rpc.encode_state ~id ~block query)
    (Rpc.decode_state_response ~id ~block query)

let request_at provider ?block rpc_request =
  match block with
  | None -> request provider rpc_request
  | Some block -> request provider (Rpc.at_block block rpc_request)

let read provider ?block call =
  match Call.encode call with
  | Error error ->
      Error
        (Error.Encode
           {
             method_ = Call.name call;
             reason = Format.asprintf "%a" Abi.pp_error error;
           })
  | Ok data -> (
      let rpc_call = Rpc.Call.make ~to_:(Call.target call) ~data () in
      match
        request_at provider ?block
          (Rpc.Call { call = rpc_call; block = Block.Latest })
      with
      | Error _ as error -> error
      | Ok return_data -> (
          match Call.decode call return_data with
          | Ok _ as result -> result
          | Error error ->
              Error
                (Error.Decode
                   {
                     method_ = Call.name call;
                     reason = Format.asprintf "%a" Abi.pp_error error;
                   })))

let multicall provider ?block batch =
  match Multicall.calldata batch with
  | Error error ->
      Error
        (Error.Encode
           {
             method_ = "eth_call";
             reason = Format.asprintf "%a" Multicall.pp_error error;
           })
  | Ok data -> (
      let value =
        match Multicall.total_value batch with
        | Ok value when not (U256.equal value U256.zero) -> Ok (Some value)
        | Ok _ -> Ok None
        | Error Multicall.Value_overflow ->
            Error
              (Error.Encode
                 {
                   method_ = "eth_call";
                   reason = "the total value overflows 256 bits";
                 })
        | Error error ->
            Error
              (Error.Encode
                 {
                   method_ = "eth_call";
                   reason = Format.asprintf "%a" Multicall.pp_error error;
                 })
      in
      match value with
      | Error _ as error -> error
      | Ok value -> (
          let call = Rpc.Call.make ~to_:Multicall.address ~data ?value () in
          match
            request_at provider ?block (Rpc.Call { call; block = Block.Latest })
          with
          | Error _ as error -> error
          | Ok return_data -> (
              match Multicall.decode batch return_data with
              | Ok _ as result -> result
              | Error (Multicall.Call_failed failure) ->
                  Error (Error.Reverted failure.revert)
              | Error (Multicall.Encode _ as error) ->
                  Error
                    (Error.Encode
                       {
                         method_ = "eth_call";
                         reason = Format.asprintf "%a" Multicall.pp_error error;
                       })
              | Error error ->
                  Error
                    (Error.Decode
                       {
                         method_ = "eth_call";
                         reason = Format.asprintf "%a" Multicall.pp_error error;
                       }))))

let timeout_error provider =
  Error
    (Error.Transport
       { endpoint = Transport.name provider.transport; reason = Timeout })

let wait_for_receipt provider ~clock ?(confirmations = 1)
    ?(poll_interval_s = 1.0) ?timeout_s hash =
  if confirmations < 1 then
    invalid_arg "Provider.wait_for_receipt: confirmations must be positive";
  if (not (Float.is_finite poll_interval_s)) || poll_interval_s <= 0. then
    invalid_arg "Provider.wait_for_receipt: poll_interval_s must be positive";
  (match timeout_s with
  | Some seconds when (not (Float.is_finite seconds)) || seconds <= 0. ->
      invalid_arg "Provider.wait_for_receipt: timeout_s must be positive"
  | _ -> ());
  let deadline =
    Option.map (fun seconds -> Eio.Time.now clock +. seconds) timeout_s
  in
  let exception Receipt_timeout in
  let poll : type a. a Rpc.request -> (a, Error.t) result =
   fun rpc ->
    let result = request provider rpc in
    (match deadline with
    | Some at when Eio.Time.now clock >= at -> raise Receipt_timeout
    | _ -> ());
    result
  in
  let wait () = Eio.Time.sleep clock poll_interval_s in
  let rec loop () =
    match poll (Rpc.Receipt_by_hash hash) with
    | Error error when Error.is_retryable error ->
        wait ();
        loop ()
    | Error _ as error -> error
    | Ok None ->
        wait ();
        loop ()
    | Ok (Some receipt) -> (
        if confirmations <= 1 then Ok receipt
        else
          match poll Rpc.Block_number with
          | Error error when Error.is_retryable error ->
              wait ();
              loop ()
          | Error _ as error -> error
          | Ok head ->
              let target =
                Z.add receipt.block_number (Z.of_int (confirmations - 1))
              in
              if Z.compare head target >= 0 then Ok receipt
              else (
                wait ();
                loop ()))
  in
  match deadline with
  | None -> loop ()
  | Some at ->
      Eio.Fiber.first
        (fun () ->
          Eio.Time.sleep_until clock at;
          timeout_error provider)
        (fun () -> try loop () with Receipt_timeout -> timeout_error provider)

let create ?chain_id transport =
  let endpoints = Transport.endpoints transport in
  match endpoints with
  | [] ->
      Error
        (Error.Transport
           { endpoint = Transport.name transport; reason = No_endpoints })
  | first :: rest -> (
      match send_request first 1 Rpc.Chain_id with
      | Error _ as error -> error
      | Ok actual -> (
          let rec verify = function
            | [] -> Ok actual
            | endpoint :: rest -> (
                match send_request endpoint 1 Rpc.Chain_id with
                | Error _ as error -> error
                | Ok other when Z.equal other actual -> verify rest
                | Ok other ->
                    Error
                      (Error.Decode
                         {
                           method_ = "eth_chainId";
                           reason =
                             Format.asprintf
                               "endpoint %s reports chain id %s; the first \
                                endpoint reports %s"
                               (Transport.name endpoint) (Z.to_string other)
                               (Z.to_string actual);
                         }))
          in
          match verify rest with
          | Error _ as error -> error
          | Ok _ -> (
              match chain_id with
              | Some expected when not (Z.equal expected actual) ->
                  Error
                    (Error.Decode
                       {
                         method_ = "eth_chainId";
                         reason =
                           Format.asprintf "expected chain id %s, got %s"
                             (Z.to_string expected) (Z.to_string actual);
                       })
              | _ ->
                  Ok { transport; next_id = Atomic.make 1; chain_id = actual }))
      )

let chain_id provider = provider.chain_id
