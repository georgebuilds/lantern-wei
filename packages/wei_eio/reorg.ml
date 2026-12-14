open Wei

type reverted = { block_number : int64; block_hash : Hash.t }

let error method_ reason = Error (Error.Decode { method_; reason })

let header_by_number provider number =
  match
    Provider.request provider
      (Rpc.Block_by_number { number = Block.Number (Z.of_int64 number) })
  with
  | Ok (Some block) -> Ok (Some block.header)
  | Ok None -> Ok None
  | Error error -> Error error

let header_by_hash provider hash =
  match Provider.request provider (Rpc.Block_by_hash { hash }) with
  | Ok (Some block) -> Ok (Some block.header)
  | Ok None -> Ok None
  | Error error -> Error error

let rec follow provider ~start_block ~old_hash ~old_number ~acc =
  if Int64.compare old_number start_block < 0 then Ok (List.rev acc, None)
  else
    match header_by_number provider old_number with
    | Error error -> Error error
    | Ok (Some header) when Hash.equal header.hash old_hash ->
        Ok (List.rev acc, Some (old_number, old_hash))
    | Ok _ -> (
        match header_by_hash provider old_hash with
        | Error error -> Error error
        | Ok None ->
            error "eth_getBlockByHash"
              (Printf.sprintf "missing orphaned block %Ld" old_number)
        | Ok (Some header) ->
            if
              (not (Hash.equal header.hash old_hash))
              || not (Z.equal header.number (Z.of_int64 old_number))
            then
              error "eth_getBlockByHash"
                (Printf.sprintf
                   "header mismatch for orphaned block %Ld: got block %s (%s)"
                   old_number
                   (Z.to_string header.number)
                   (Hash.to_hex header.hash))
            else
              let reverted =
                { block_number = old_number; block_hash = old_hash }
              in
              if Int64.equal old_number start_block then
                Ok (List.rev (reverted :: acc), None)
              else
                follow provider ~start_block ~old_hash:header.parent_hash
                  ~old_number:(Int64.pred old_number) ~acc:(reverted :: acc))

let find_common provider ~start_block ~cursor:(number, hash) =
  if Int64.compare start_block 0L < 0 then
    invalid_arg "Reorg.find_common: start_block must not be negative";
  if Int64.compare number 0L < 0 then
    invalid_arg "Reorg.find_common: cursor block number must not be negative";
  match header_by_number provider number with
  | Error error -> Error error
  | Ok (Some header) when Hash.equal header.hash hash ->
      Ok ([], Some (number, hash))
  | Ok _ ->
      follow provider ~start_block ~old_hash:hash ~old_number:number ~acc:[]
