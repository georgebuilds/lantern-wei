type t = {
  counts : (string, int) Hashtbl.t;
  blocks : (string, int64) Hashtbl.t;
  mutable reverts : int64 list;
}

let create () =
  { counts = Hashtbl.create 32; blocks = Hashtbl.create 32; reverts = [] }

let key log =
  Printf.sprintf "%s:%s"
    (Wei.Hash.to_hex log.Wei.Log.transaction_hash)
    (Z.to_string log.Wei.Log.log_index)

let on_event t _tx log (_event : Transfer.t) =
  let key = key log in
  Hashtbl.replace t.blocks key (Z.to_int64 log.Wei.Log.block_number);
  let count = Option.value (Hashtbl.find_opt t.counts key) ~default:0 in
  Hashtbl.replace t.counts key (count + 1)

let on_revert t _tx (reverted : Wei_camavel.Indexer.reverted) =
  t.reverts <- reverted.block_number :: t.reverts;
  let keys =
    Hashtbl.fold
      (fun key number acc ->
        if Int64.equal number reverted.block_number then key :: acc else acc)
      t.blocks []
  in
  List.iter
    (fun key ->
      Hashtbl.remove t.blocks key;
      Hashtbl.remove t.counts key)
    keys

let applied t = Hashtbl.to_seq t.counts |> List.of_seq
let applied_count t = Hashtbl.length t.counts

let total_applications t =
  Hashtbl.fold (fun _ count acc -> acc + count) t.counts 0

let reverted_blocks t = List.rev t.reverts
let clear_reverts t = t.reverts <- []
