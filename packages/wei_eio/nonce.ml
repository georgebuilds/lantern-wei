open Wei

type entry = { lock : Eio.Mutex.t; mutable next : U256.t option }
type t = { entries : (string, entry) Hashtbl.t; table : Mutex.t }

let create () = { entries = Hashtbl.create 8; table = Mutex.create () }

let entry_for manager address =
  let key = Address.to_bytes address in
  Mutex.lock manager.table;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock manager.table)
    (fun () ->
      match Hashtbl.find_opt manager.entries key with
      | Some entry -> entry
      | None ->
          let entry = { lock = Eio.Mutex.create (); next = None } in
          Hashtbl.add manager.entries key entry;
          entry)

let lowercase_contains text needle =
  let text = String.lowercase_ascii text in
  let needle = String.lowercase_ascii needle in
  let text_length = String.length text
  and needle_length = String.length needle in
  let rec search index =
    if index + needle_length > text_length then false
    else if String.sub text index needle_length = needle then true
    else search (index + 1)
  in
  needle_length = 0 || search 0

let is_nonce_error = function
  | Error.Rpc { message; _ } -> lowercase_contains message "nonce"
  | _ -> false

let pending_nonce provider address =
  match
    Provider_core.request provider
      (Rpc.Nonce { address; block = Block.Pending })
  with
  | Error _ as error -> error
  | Ok value -> (
      match U256.of_z value with
      | Ok nonce -> Ok nonce
      | Error `Out_of_range ->
          Error
            (Error.Decode
               {
                 method_ = "eth_getTransactionCount";
                 reason = "the pending nonce is outside the 256-bit range";
               }))

let fetch_nonce entry provider address =
  match pending_nonce provider address with
  | Error _ as error -> error
  | Ok nonce ->
      entry.next <- Some nonce;
      Ok nonce

let with_lock entry fn =
  Eio.Mutex.lock entry.lock;
  Fun.protect ~finally:(fun () -> Eio.Mutex.unlock entry.lock) fn

let with_nonce manager provider address fn =
  let entry = entry_for manager address in
  with_lock entry (fun () ->
      let rec attempt ~retried =
        let next =
          match entry.next with
          | Some nonce -> Ok nonce
          | None -> fetch_nonce entry provider address
        in
        match next with
        | Error _ as error -> error
        | Ok nonce -> (
            match fn ~nonce with
            | Ok _ as result ->
                (match U256.add nonce U256.one with
                | next -> entry.next <- Some next
                | exception U256.Overflow -> entry.next <- None);
                result
            | Error error as result ->
                if (not retried) && is_nonce_error error then
                  match fetch_nonce entry provider address with
                  | Error _ -> result
                  | Ok _ -> attempt ~retried:true
                else result
            | exception (Eio.Cancel.Cancelled _ as exn) ->
                entry.next <- None;
                raise exn)
      in
      attempt ~retried:false)

let resync manager provider address =
  let entry = entry_for manager address in
  with_lock entry (fun () -> fetch_nonce entry provider address)

let peek manager address =
  let entry = entry_for manager address in
  with_lock entry (fun () -> entry.next)
