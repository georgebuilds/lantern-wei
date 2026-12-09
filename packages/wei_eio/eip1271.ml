open Wei

let selector = "\x16\x26\xba\x7e"
let magic = "\x16\x26\xba\x7e"
let magic_return = magic ^ String.make 28 '\000'

let error message =
  Error (Error.Encode { method_ = "isValidSignature"; reason = message })

let verify provider ~address ~digest ~signature =
  match
    Abi.encode_call ~selector
      Abi.[ Fixed_bytes 32; Bytes ]
      (Hash.to_bytes digest) signature
  with
  | Error abi_error -> error (Format.asprintf "%a" Abi.pp_error abi_error)
  | Ok data -> (
      let call = Rpc.Call.make ~to_:address ~data () in
      match
        Provider.request provider (Rpc.Call { call; block = Block.Latest })
      with
      | Ok result -> Ok (String.equal result magic_return)
      | Error (Error.Reverted _) -> Ok false
      | Error error -> Error error)
