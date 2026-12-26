open Wei

type expectation = {
  domain : string;
  uri : string;
  chain_id : U256.t;
  nonce : string;
  issued_after : float;
  now : float;
  skew_s : float;
}

type error =
  | Domain_mismatch of { expected : string; actual : string }
  | Scheme_mismatch of { expected : string; actual : string }
  | Uri_mismatch of { expected : string; actual : string }
  | Chain_mismatch of { expected : string; actual : string }
  | Nonce_mismatch
  | Issued_in_future
  | Expired_message
  | Not_yet_valid
  | Stale_message
  | Invalid_signature
  | Signature_check_failed of Error.t

let pp_error formatter = function
  | Domain_mismatch { expected; actual } ->
      Format.fprintf formatter "SIWE domain mismatch: expected %S, got %S"
        expected actual
  | Scheme_mismatch { expected; actual } ->
      Format.fprintf formatter "SIWE scheme mismatch: expected %S, got %S"
        expected actual
  | Uri_mismatch { expected; actual } ->
      Format.fprintf formatter "SIWE URI mismatch: expected %S, got %S" expected
        actual
  | Chain_mismatch { expected; actual } ->
      Format.fprintf formatter "SIWE chain mismatch: expected %s, got %s"
        expected actual
  | Nonce_mismatch ->
      Format.pp_print_string formatter "The SIWE nonce does not match"
  | Issued_in_future ->
      Format.pp_print_string formatter
        "The SIWE message is issued in the future"
  | Expired_message ->
      Format.pp_print_string formatter "The SIWE message has expired"
  | Not_yet_valid ->
      Format.pp_print_string formatter "The SIWE message is not valid yet"
  | Stale_message ->
      Format.pp_print_string formatter
        "The SIWE message predates the pending nonce"
  | Invalid_signature ->
      Format.pp_print_string formatter "The SIWE signature is invalid"
  | Signature_check_failed error ->
      Format.fprintf formatter "EIP-1271 signature check failed: %a" Error.pp
        error

let error_to_string error = Format.asprintf "%a" pp_error error

let error_code = function
  | Domain_mismatch _ -> "domain_mismatch"
  | Scheme_mismatch _ -> "scheme_mismatch"
  | Uri_mismatch _ -> "uri_mismatch"
  | Chain_mismatch _ -> "chain_mismatch"
  | Nonce_mismatch -> "nonce_mismatch"
  | Issued_in_future -> "issued_in_future"
  | Expired_message -> "expired_message"
  | Not_yet_valid -> "not_yet_valid"
  | Stale_message -> "stale_message"
  | Invalid_signature -> "invalid_signature"
  | Signature_check_failed _ -> "signature_check_failed"

let constant_time_equal left right =
  Int.equal (String.length left) (String.length right) && Eqaf.equal left right

let ptime_of_rfc3339 text =
  match Ptime.of_rfc3339 text with
  | Ok (time, _, _) -> Some (Ptime.to_float_s time)
  | Error _ -> None

let rec check_time expectation message =
  let skew = expectation.skew_s in
  match ptime_of_rfc3339 (Siwe.issued_at message) with
  | None -> Error Invalid_signature
  | Some issued_at -> (
      if issued_at > expectation.now +. skew then Error Issued_in_future
      else if issued_at < expectation.issued_after -. skew then
        Error Stale_message
      else
        match Siwe.expiration_time message with
        | Some expiration -> (
            match ptime_of_rfc3339 expiration with
            | Some expiration when expectation.now > expiration +. skew ->
                Error Expired_message
            | Some _ -> check_not_before expectation message
            | None -> Error Invalid_signature)
        | None -> check_not_before expectation message)

and check_not_before expectation message =
  match Siwe.not_before message with
  | None -> Ok ()
  | Some not_before -> (
      match ptime_of_rfc3339 not_before with
      | Some not_before when expectation.now +. expectation.skew_s < not_before
        ->
          Error Not_yet_valid
      | Some _ -> Ok ()
      | None -> Error Invalid_signature)

let signature_of_raw raw =
  match Signature.of_bytes raw with
  | Ok signature -> Some signature
  | Error _ -> (
      match Signature.of_compact raw with
      | Ok signature -> Some signature
      | Error _ -> None)

let verify_signature ?eip1271 message raw =
  let local_ok =
    match signature_of_raw raw with
    | None -> false
    | Some signature -> (
        match Siwe.verify message signature with
        | Ok () -> true
        | Error _ -> false)
  in
  if local_ok then Ok ()
  else
    match eip1271 with
    | None -> Error Invalid_signature
    | Some check -> (
        match
          check ~address:(Siwe.address message) ~digest:(Siwe.hash message)
            ~signature:raw
        with
        | Ok true -> Ok ()
        | Ok false -> Error Invalid_signature
        | Error error -> Error (Signature_check_failed error))

let expected_scheme uri =
  match Uri.scheme (Uri.of_string uri) with
  | Some scheme when not (String.equal scheme "") ->
      String.lowercase_ascii scheme
  | _ -> "https"

let actual_scheme message =
  match Siwe.scheme message with Some scheme -> scheme | None -> "https"

let decode_signature_hex text =
  let length = String.length text in
  let body =
    if length >= 2 && text.[0] = '0' && (text.[1] = 'x' || text.[1] = 'X') then
      String.sub text 2 (length - 2)
    else text
  in
  Hex.decode ("0x" ^ body)

let verify ?eip1271 message ~signature expectation =
  let actual_domain = Siwe.domain message in
  if not (String.equal actual_domain expectation.domain) then
    Error
      (Domain_mismatch { expected = expectation.domain; actual = actual_domain })
  else
    let expected_scheme = expected_scheme expectation.uri in
    let actual_scheme = actual_scheme message in
    if not (String.equal (String.lowercase_ascii actual_scheme) expected_scheme)
    then
      Error
        (Scheme_mismatch { expected = expected_scheme; actual = actual_scheme })
    else
      let actual_uri = Siwe.uri message in
      if not (String.equal actual_uri expectation.uri) then
        Error (Uri_mismatch { expected = expectation.uri; actual = actual_uri })
      else
        let actual_chain = Siwe.chain_id message in
        if not (U256.equal actual_chain expectation.chain_id) then
          Error
            (Chain_mismatch
               {
                 expected = U256.to_string expectation.chain_id;
                 actual = U256.to_string actual_chain;
               })
        else if not (constant_time_equal (Siwe.nonce message) expectation.nonce)
        then Error Nonce_mismatch
        else
          match check_time expectation message with
          | Error _ as error -> error
          | Ok () -> (
              match decode_signature_hex signature with
              | Error _ -> Error Invalid_signature
              | Ok raw -> verify_signature ?eip1271 message raw)
