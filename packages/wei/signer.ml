type payload =
  | Transaction of Transaction.unsigned
  | Message of string
  | Typed_data of Typed_data.dynamic
  | Authorization of Transaction.authorization

type t = {
  address : Address.t;
  sign : payload -> (Signature.t, Error.t) result;
}

let digest = function
  | Transaction transaction -> (
      match Transaction.signing_hash transaction with
      | Ok digest -> digest
      | Error error ->
          invalid_arg
            (Format.asprintf "Signer.digest: invalid transaction: %a"
               Transaction.pp_error error))
  | Message message -> Message.hash message
  | Typed_data typed_data -> Typed_data.hash_dynamic typed_data
  | Authorization authorization -> (
      match
        Transaction.authorization_hash ~chain_id:authorization.chain_id
          ~address:authorization.address ~nonce:authorization.nonce
      with
      | Ok digest -> digest
      | Error error ->
          invalid_arg
            (Format.asprintf "Signer.digest: invalid authorization: %a"
               Transaction.pp_error error))

let pp_payload ppf = function
  | Transaction transaction ->
      Format.fprintf ppf "transaction(%a)" Transaction.pp_unsigned transaction
  | Message message ->
      Format.fprintf ppf "message(%d bytes)" (String.length message)
  | Typed_data typed_data ->
      Format.fprintf ppf "typed_data(%a)" Typed_data.pp_dynamic typed_data
  | Authorization authorization ->
      Format.fprintf ppf "authorization(%a)" Transaction.pp_authorization
        authorization
