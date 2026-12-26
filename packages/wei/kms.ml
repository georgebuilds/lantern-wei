type error =
  | Invalid_der of Signature.error
  | Recovery_failed
  | Wrong_address of { expected : Address.t; recovered : Address.t }

let pp_error ppf = function
  | Invalid_der error ->
      Format.fprintf ppf "invalid DER signature: %a" Signature.pp_error error
  | Recovery_failed ->
      Format.pp_print_string ppf "neither recovery parity produced a key"
  | Wrong_address { expected; recovered } ->
      Format.fprintf ppf "signature recovers %a, expected %a" Address.pp
        recovered Address.pp expected

let signature_of_der ~digest ~der ~expected =
  match Signature.of_der der with
  | Error error -> Error (Invalid_der error)
  | Ok components ->
      let rec attempt recovered = function
        | [] -> (
            match recovered with
            | Some recovered -> Error (Wrong_address { expected; recovered })
            | None -> Error Recovery_failed)
        | parity :: rest -> (
            match Signature.of_components components ~parity with
            | Error error -> Error (Invalid_der error)
            | Ok candidate -> (
                match Signature.recover_address digest candidate with
                | Error _ -> attempt recovered rest
                | Ok address when Address.equal address expected -> (
                    let signature = Signature.normalize_low_s candidate in
                    match Signature.recover_address digest signature with
                    | Ok check when Address.equal check expected -> Ok signature
                    | _ -> Error Recovery_failed)
                | Ok address -> attempt (Some address) rest))
      in
      attempt None [ Signature.Even; Signature.Odd ]

let signer ~address ~sign_der =
  {
    Signer.address;
    sign =
      (fun payload ->
        let preflight =
          match payload with
          | Signer.Transaction unsigned -> (
              match Transaction.validate_for_signing unsigned with
              | Ok () -> Ok ()
              | Error error ->
                  Error
                    (Error.Signer
                       (Format.asprintf "%a" Transaction.pp_error error)))
          | Signer.Message _ | Signer.Typed_data _ | Signer.Authorization _ ->
              Ok ()
        in
        match preflight with
        | Error _ as error -> error
        | Ok () -> (
            match Signer.digest payload with
            | digest -> (
                match sign_der ~digest with
                | Error _ as error -> error
                | Ok der -> (
                    match signature_of_der ~digest ~der ~expected:address with
                    | Ok signature -> Ok signature
                    | Error error ->
                        Error
                          (Error.Signer (Format.asprintf "%a" pp_error error))))
            | exception Invalid_argument message -> Error (Error.Signer message)
            ));
  }
