open Wei

let ( let* ) = Result.bind

type signer = {
  address : Address.t;
  sign : Transaction.unsigned -> (Signature.t, Error.t) result;
}

type t = { provider : Provider_core.t; signer : signer; nonces : Nonce.t }

let create ?nonces provider signer =
  let nonces = Option.value nonces ~default:(Nonce.create ()) in
  { provider; signer; nonces }

let address wallet = wallet.signer.address

let nonce wallet =
  Nonce.resync wallet.nonces wallet.provider wallet.signer.address

let submit wallet unsigned =
  match wallet.signer.sign unsigned with
  | Error _ as error -> error
  | Ok signature -> (
      match Transaction.sign_with unsigned signature with
      | Error error ->
          Error (Error.Signer (Format.asprintf "%a" Transaction.pp_error error))
      | Ok signed -> (
          let raw = Transaction.encode signed in
          match
            Provider_core.request wallet.provider (Rpc.Send_raw_transaction raw)
          with
          | Error _ as error -> error
          | Ok hash -> Ok (signed, hash)))

let write_builder wallet ~build =
  Nonce.with_nonce wallet.nonces wallet.provider wallet.signer.address
    (fun ~nonce ->
      match build ~nonce with
      | Error _ as error -> error
      | Ok unsigned -> submit wallet unsigned)

let u256_of_z method_ value =
  match U256.of_z value with
  | Ok value -> Ok value
  | Error _ ->
      Error
        (Error.Decode
           { method_; reason = "the node returned a value above uint256" })

let encode_call call =
  match Call.encode call with
  | Ok data -> Ok data
  | Error error ->
      Error
        (Error.Encode
           {
             method_ = Call.name call;
             reason = Format.asprintf "%a" Abi.pp_error error;
           })

let estimate_gas wallet ~target ~value ~data =
  let call = Rpc.Call.make ~from:(address wallet) ~to_:target ~value ~data () in
  match
    Provider_core.request wallet.provider
      (Rpc.Estimate_gas { call; block = None })
  with
  | Error _ as error -> error
  | Ok gas -> u256_of_z "eth_estimateGas" gas

let default_gas_price wallet =
  match Provider_core.request wallet.provider Rpc.Gas_price with
  | Error _ as error -> error
  | Ok price -> u256_of_z "eth_gasPrice" price

let write_value wallet ?gas ?gas_price ~value call =
  match encode_call call with
  | Error _ as error -> error
  | Ok data ->
      Nonce.with_nonce wallet.nonces wallet.provider wallet.signer.address
        (fun ~nonce ->
          let* gas =
            match gas with
            | Some gas -> Ok gas
            | None ->
                estimate_gas wallet ~target:(Call.target call) ~value ~data
          in
          let* gas_price =
            match gas_price with
            | Some price -> Ok price
            | None -> default_gas_price wallet
          in
          let* chain_id =
            u256_of_z "eth_chainId" (Provider_core.chain_id wallet.provider)
          in
          let unsigned =
            Transaction.Legacy
              {
                chain_id = Some chain_id;
                nonce;
                gas_price;
                gas;
                to_ = Some (Call.target call);
                value;
                data;
              }
          in
          match submit wallet unsigned with
          | Error _ as error -> error
          | Ok (_, hash) -> Ok hash)

let write wallet ?gas ?gas_price call =
  write_value wallet ?gas ?gas_price ~value:U256.zero call

let write_payable wallet ~value ?gas ?gas_price call =
  write_value wallet ?gas ?gas_price ~value call
