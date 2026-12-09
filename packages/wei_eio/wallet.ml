open Wei

type signer = {
  address : Address.t;
  sign : Transaction.unsigned -> (Signature.t, Error.t) result;
}

type t = { provider : Provider.t; signer : signer; nonces : Nonce.t }

let create ?nonces provider signer =
  let nonces = Option.value nonces ~default:(Nonce.create ()) in
  { provider; signer; nonces }

let address wallet = wallet.signer.address

let nonce wallet =
  Nonce.resync wallet.nonces wallet.provider wallet.signer.address

let write wallet ~build =
  Nonce.with_nonce wallet.nonces wallet.provider wallet.signer.address
    (fun ~nonce ->
      match build ~nonce with
      | Error _ as error -> error
      | Ok unsigned -> (
          match wallet.signer.sign unsigned with
          | Error _ as error -> error
          | Ok signature -> (
              match Transaction.sign_with unsigned signature with
              | Error error ->
                  Error
                    (Error.Signer
                       (Format.asprintf "%a" Transaction.pp_error error))
              | Ok signed -> (
                  let raw = Transaction.encode signed in
                  match
                    Provider.request wallet.provider
                      (Rpc.Send_raw_transaction raw)
                  with
                  | Error _ as error -> error
                  | Ok hash -> Ok (signed, hash)))))
