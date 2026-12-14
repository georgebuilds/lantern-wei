(* Ethereum transaction envelopes.

   Unsigned and signed transactions are distinct types. A signed value carries
   a recoverable low-s signature. Decoding enforces canonical RLP integers,
   exact field counts, valid addresses, low s, type-specific obligations, and
   EIP-155 chain-id encoding. EIP-4844 is envelope-only: versioned hashes are
   carried, but blobs, commitments, proofs, and KZG are out of scope. *)

type access = { address : Address.t; storage_keys : Hash.t list }

type authorization = {
  chain_id : U256.t;
  address : Address.t;
  nonce : U256.t;
  signature : Signature.t;
}

type legacy = {
  chain_id : U256.t option;
  nonce : U256.t;
  gas_price : U256.t;
  gas : U256.t;
  to_ : Address.t option;
  value : U256.t;
  data : string;
}

type eip2930 = {
  chain_id : U256.t;
  nonce : U256.t;
  gas_price : U256.t;
  gas : U256.t;
  to_ : Address.t option;
  value : U256.t;
  data : string;
  access_list : access list;
}

type eip1559 = {
  chain_id : U256.t;
  nonce : U256.t;
  max_priority_fee_per_gas : U256.t;
  max_fee_per_gas : U256.t;
  gas : U256.t;
  to_ : Address.t option;
  value : U256.t;
  data : string;
  access_list : access list;
}

type eip4844 = {
  chain_id : U256.t;
  nonce : U256.t;
  max_priority_fee_per_gas : U256.t;
  max_fee_per_gas : U256.t;
  gas : U256.t;
  to_ : Address.t;
  value : U256.t;
  data : string;
  access_list : access list;
  max_fee_per_blob_gas : U256.t;
  blob_versioned_hashes : Hash.t list;
}

type eip7702 = {
  chain_id : U256.t;
  nonce : U256.t;
  max_priority_fee_per_gas : U256.t;
  max_fee_per_gas : U256.t;
  gas : U256.t;
  to_ : Address.t;
  value : U256.t;
  data : string;
  access_list : access list;
  authorization_list : authorization list;
}

type unsigned =
  | Legacy of legacy
  | Eip2930 of eip2930
  | Eip1559 of eip1559
  | Eip4844 of eip4844
  | Eip7702 of eip7702

type signed = { unsigned : unsigned; signature : Signature.t }

type error =
  | Rlp of Rlp.error
  | Empty_transaction
  | Unsupported_type of int
  | Expected_list of string
  | Expected_string of string
  | Wrong_field_count of { kind : string; expected : int; actual : int }
  | Invalid_address of string
  | Invalid_storage_key
  | Invalid_blob_hash_length of int
  | Invalid_integer of string
  | Integer_too_large of string
  | Missing_to of string
  | Invalid_v of U256.t
  | Invalid_chain_id
  | Chain_id_too_large
  | Invalid_y_parity of U256.t
  | Invalid_signature of Signature.error
  | High_s
  | Invalid_blob_hash of int
  | Empty_blob_hashes
  | Empty_authorization_list
  | Priority_fee_above_max_fee
  | Authorization_nonce_too_large
  | Authorization_chain_id_mismatch of { expected : U256.t; actual : U256.t }

let pp_error ppf = function
  | Rlp error -> Rlp.pp_error ppf error
  | Empty_transaction -> Format.pp_print_string ppf "the transaction is empty"
  | Unsupported_type byte ->
      Format.fprintf ppf "unsupported transaction type 0x%02x" byte
  | Expected_list what -> Format.fprintf ppf "%s is not an RLP list" what
  | Expected_string what -> Format.fprintf ppf "%s is not an RLP string" what
  | Wrong_field_count { kind; expected; actual } ->
      Format.fprintf ppf "%s has %d fields, expected %d" kind actual expected
  | Invalid_address what -> Format.fprintf ppf "invalid %s address" what
  | Invalid_storage_key ->
      Format.pp_print_string ppf "storage key must be 32 bytes"
  | Invalid_blob_hash_length length ->
      Format.fprintf ppf "blob versioned hash must be 32 bytes, got %d" length
  | Invalid_integer what ->
      Format.fprintf ppf "%s is not a canonical integer" what
  | Integer_too_large what -> Format.fprintf ppf "%s is too large" what
  | Missing_to kind ->
      Format.fprintf ppf "%s transaction requires a destination" kind
  | Invalid_v v -> Format.fprintf ppf "invalid legacy v value %a" U256.pp v
  | Invalid_chain_id -> Format.pp_print_string ppf "chain id must be positive"
  | Chain_id_too_large ->
      Format.pp_print_string ppf "chain id is too large for an EIP-155 v value"
  | Invalid_y_parity value ->
      Format.fprintf ppf "invalid y parity %a" U256.pp value
  | Invalid_signature error -> Signature.pp_error ppf error
  | High_s -> Format.pp_print_string ppf "signature s is not low"
  | Invalid_blob_hash index ->
      Format.fprintf ppf "blob versioned hash %d has an unknown version" index
  | Empty_blob_hashes ->
      Format.pp_print_string ppf
        "a type-3 transaction needs blob versioned hashes"
  | Empty_authorization_list ->
      Format.pp_print_string ppf "a type-4 transaction needs authorizations"
  | Priority_fee_above_max_fee ->
      Format.pp_print_string ppf "max priority fee exceeds max fee"
  | Authorization_nonce_too_large ->
      Format.pp_print_string ppf "authorization nonce does not fit in 64 bits"
  | Authorization_chain_id_mismatch { expected; actual } ->
      Format.fprintf ppf
        "authorization chain id %a does not match transaction chain id %a"
        U256.pp actual U256.pp expected

let ( let* ) = Result.bind
let ( let+ ) result f = Result.map f result

let ( and+ ) left right =
  match left with
  | Error _ as error -> error
  | Ok left -> (
      match right with Error _ as error -> error | Ok right -> Ok (left, right))

let rec map_result f = function
  | [] -> Ok []
  | value :: rest ->
      let* value = f value in
      let* rest = map_result f rest in
      Ok (value :: rest)

let two_64 = Z.shift_left Z.one 64
let zero = U256.zero
let one = U256.one
let int_to_u256 value = Internal.ok (U256.of_int value)

let minimal_bytes (value : U256.t) =
  let z = U256.to_z value in
  if Z.equal z Z.zero then ""
  else
    let bytes = U256.to_be_bytes value in
    let rec first index =
      if index < 31 && bytes.[index] = '\000' then first (index + 1) else index
    in
    let start = first 0 in
    String.sub bytes start (32 - start)

let rlp_uint value = Rlp.String (minimal_bytes value)

let rlp_address = function
  | None -> Rlp.String ""
  | Some address -> Rlp.String (Address.to_bytes address)

let rlp_access (access : access) =
  Rlp.List
    [
      Rlp.String (Address.to_bytes access.address);
      Rlp.List
        (List.map
           (fun key -> Rlp.String (Hash.to_bytes key))
           access.storage_keys);
    ]

let rlp_access_list access_list = Rlp.List (List.map rlp_access access_list)

let rlp_authorization (authorization : authorization) =
  let signature = authorization.signature in
  let parity =
    match Signature.parity signature with
    | Signature.Even -> zero
    | Signature.Odd -> one
  in
  Rlp.List
    [
      rlp_uint authorization.chain_id;
      Rlp.String (Address.to_bytes authorization.address);
      rlp_uint authorization.nonce;
      rlp_uint parity;
      rlp_uint (Signature.r signature);
      rlp_uint (Signature.s signature);
    ]

let legacy_fields (transaction : legacy) =
  [
    rlp_uint transaction.nonce;
    rlp_uint transaction.gas_price;
    rlp_uint transaction.gas;
    rlp_address transaction.to_;
    rlp_uint transaction.value;
    Rlp.String transaction.data;
  ]

let eip2930_fields (transaction : eip2930) =
  [
    rlp_uint transaction.chain_id;
    rlp_uint transaction.nonce;
    rlp_uint transaction.gas_price;
    rlp_uint transaction.gas;
    rlp_address transaction.to_;
    rlp_uint transaction.value;
    Rlp.String transaction.data;
    rlp_access_list transaction.access_list;
  ]

let eip1559_fields (transaction : eip1559) =
  [
    rlp_uint transaction.chain_id;
    rlp_uint transaction.nonce;
    rlp_uint transaction.max_priority_fee_per_gas;
    rlp_uint transaction.max_fee_per_gas;
    rlp_uint transaction.gas;
    rlp_address transaction.to_;
    rlp_uint transaction.value;
    Rlp.String transaction.data;
    rlp_access_list transaction.access_list;
  ]

let eip4844_fields (transaction : eip4844) =
  [
    rlp_uint transaction.chain_id;
    rlp_uint transaction.nonce;
    rlp_uint transaction.max_priority_fee_per_gas;
    rlp_uint transaction.max_fee_per_gas;
    rlp_uint transaction.gas;
    rlp_address (Some transaction.to_);
    rlp_uint transaction.value;
    Rlp.String transaction.data;
    rlp_access_list transaction.access_list;
    rlp_uint transaction.max_fee_per_blob_gas;
    Rlp.List
      (List.map
         (fun hash -> Rlp.String (Hash.to_bytes hash))
         transaction.blob_versioned_hashes);
  ]

let eip7702_fields (transaction : eip7702) =
  [
    rlp_uint transaction.chain_id;
    rlp_uint transaction.nonce;
    rlp_uint transaction.max_priority_fee_per_gas;
    rlp_uint transaction.max_fee_per_gas;
    rlp_uint transaction.gas;
    rlp_address (Some transaction.to_);
    rlp_uint transaction.value;
    Rlp.String transaction.data;
    rlp_access_list transaction.access_list;
    Rlp.List (List.map rlp_authorization transaction.authorization_list);
  ]

let validate_uint64 what value =
  if Z.compare (U256.to_z value) two_64 >= 0 then Error (Integer_too_large what)
  else Ok ()

(* EIP-2681 caps an account nonce at 2^64 - 1, and a transaction with nonce
   2^64 - 1 is invalid because executing it would overflow the account nonce. *)
let validate_nonce value =
  if Z.compare (U256.to_z value) (Z.pred two_64) >= 0 then
    Error (Integer_too_large "nonce")
  else Ok ()

let validate_chain_id value =
  if U256.equal value zero then Error Invalid_chain_id else Ok ()

let validate_fee_relation max_priority max_fee =
  if U256.compare max_priority max_fee > 0 then Error Priority_fee_above_max_fee
  else Ok ()

let max_legacy_chain_id = Z.sub (Z.shift_left Z.one 255) (Z.of_int 19)

let validate_legacy_chain_id = function
  | None -> Ok ()
  | Some chain_id ->
      let* () = validate_chain_id chain_id in
      (* 2 * chain_id + 36 must fit in a uint256 v value (<= 2^256 - 1), so
         chain_id <= 2^255 - 19. *)
      if Z.compare (U256.to_z chain_id) max_legacy_chain_id > 0 then
        Error Chain_id_too_large
      else Ok ()

let validate_common nonce gas =
  let* () = validate_nonce nonce in
  validate_uint64 "gas" gas

let validate = function
  | Legacy transaction ->
      let* () = validate_common transaction.nonce transaction.gas in
      validate_legacy_chain_id transaction.chain_id
  | Eip2930 transaction ->
      let* () = validate_common transaction.nonce transaction.gas in
      validate_chain_id transaction.chain_id
  | Eip1559 transaction ->
      let* () = validate_common transaction.nonce transaction.gas in
      let* () = validate_chain_id transaction.chain_id in
      validate_fee_relation transaction.max_priority_fee_per_gas
        transaction.max_fee_per_gas
  | Eip4844 transaction ->
      let* () = validate_common transaction.nonce transaction.gas in
      let* () = validate_chain_id transaction.chain_id in
      let* () =
        validate_fee_relation transaction.max_priority_fee_per_gas
          transaction.max_fee_per_gas
      in
      if transaction.blob_versioned_hashes = [] then Error Empty_blob_hashes
      else
        List.mapi
          (fun index hash ->
            if (Hash.to_bytes hash).[0] <> '\001' then
              Error (Invalid_blob_hash index)
            else Ok ())
          transaction.blob_versioned_hashes
        |> List.fold_left
             (fun result next ->
               let* () = result in
               next)
             (Ok ())
  | Eip7702 transaction ->
      let* () = validate_common transaction.nonce transaction.gas in
      let* () = validate_chain_id transaction.chain_id in
      let* () =
        validate_fee_relation transaction.max_priority_fee_per_gas
          transaction.max_fee_per_gas
      in
      if transaction.authorization_list = [] then Error Empty_authorization_list
      else
        List.fold_left
          (fun result (authorization : authorization) ->
            let* () = result in
            let* () =
              if Z.compare (U256.to_z authorization.nonce) (Z.pred two_64) >= 0
              then Error Authorization_nonce_too_large
              else Ok ()
            in
            if Signature.is_low_s authorization.signature then Ok ()
            else Error High_s)
          (Ok ()) transaction.authorization_list

let unsigned signed = signed.unsigned
let signature signed = signed.signature

let validate_for_signing unsigned =
  let* () = validate unsigned in
  match unsigned with
  | Legacy _ | Eip2930 _ | Eip1559 _ | Eip4844 _ -> Ok ()
  | Eip7702 transaction ->
      List.fold_left
        (fun result (authorization : authorization) ->
          let* () = result in
          if
            U256.equal authorization.chain_id zero
            || U256.equal authorization.chain_id transaction.chain_id
          then Ok ()
          else
            Error
              (Authorization_chain_id_mismatch
                 {
                   expected = transaction.chain_id;
                   actual = authorization.chain_id;
                 }))
        (Ok ()) transaction.authorization_list

let attach_decoded unsigned signature =
  match validate unsigned with
  | Error error -> Error error
  | Ok () ->
      if Signature.is_low_s signature then Ok { unsigned; signature }
      else Error High_s

let sign_with unsigned signature =
  match validate_for_signing unsigned with
  | Error error -> Error error
  | Ok () ->
      if Signature.is_low_s signature then Ok { unsigned; signature }
      else Error High_s

let legacy_signing_payload (transaction : legacy) =
  let fields = legacy_fields transaction in
  match transaction.chain_id with
  | None -> Rlp.List fields
  | Some chain_id ->
      Rlp.List (fields @ [ rlp_uint chain_id; rlp_uint zero; rlp_uint zero ])

let signing_payload = function
  | Legacy transaction -> legacy_signing_payload transaction
  | Eip2930 transaction -> Rlp.List (eip2930_fields transaction)
  | Eip1559 transaction -> Rlp.List (eip1559_fields transaction)
  | Eip4844 transaction -> Rlp.List (eip4844_fields transaction)
  | Eip7702 transaction -> Rlp.List (eip7702_fields transaction)

let type_byte = function
  | Legacy _ -> None
  | Eip2930 _ -> Some 0x01
  | Eip1559 _ -> Some 0x02
  | Eip4844 _ -> Some 0x03
  | Eip7702 _ -> Some 0x04

let signing_hash unsigned =
  match validate unsigned with
  | Error error -> Error error
  | Ok () -> (
      let payload = Rlp.encode (signing_payload unsigned) in
      match type_byte unsigned with
      | None -> Ok (Keccak.hash payload)
      | Some byte -> Ok (Keccak.hash (String.make 1 (Char.chr byte) ^ payload)))

let parity_uint parity =
  match parity with Signature.Even -> zero | Signature.Odd -> one

let legacy_v (transaction : legacy) signature =
  match transaction.chain_id with
  | None ->
      let offset =
        match Signature.parity signature with
        | Signature.Even -> 27
        | Signature.Odd -> 28
      in
      int_to_u256 offset
  | Some chain_id ->
      let base =
        match Signature.parity signature with
        | Signature.Even -> 35
        | Signature.Odd -> 36
      in
      U256.add (U256.mul chain_id (int_to_u256 2)) (int_to_u256 base)

let encode signed =
  let transaction = unsigned signed in
  let signature = signature signed in
  let r = Signature.r signature and s = Signature.s signature in
  match transaction with
  | Legacy legacy ->
      Rlp.encode
        (Rlp.List
           (legacy_fields legacy
           @ [ rlp_uint (legacy_v legacy signature); rlp_uint r; rlp_uint s ]))
  | Eip2930 transaction ->
      String.make 1 '\001'
      ^ Rlp.encode
          (Rlp.List
             (eip2930_fields transaction
             @ [
                 rlp_uint (parity_uint (Signature.parity signature));
                 rlp_uint r;
                 rlp_uint s;
               ]))
  | Eip1559 transaction ->
      String.make 1 '\002'
      ^ Rlp.encode
          (Rlp.List
             (eip1559_fields transaction
             @ [
                 rlp_uint (parity_uint (Signature.parity signature));
                 rlp_uint r;
                 rlp_uint s;
               ]))
  | Eip4844 transaction ->
      String.make 1 '\003'
      ^ Rlp.encode
          (Rlp.List
             (eip4844_fields transaction
             @ [
                 rlp_uint (parity_uint (Signature.parity signature));
                 rlp_uint r;
                 rlp_uint s;
               ]))
  | Eip7702 transaction ->
      String.make 1 '\004'
      ^ Rlp.encode
          (Rlp.List
             (eip7702_fields transaction
             @ [
                 rlp_uint (parity_uint (Signature.parity signature));
                 rlp_uint r;
                 rlp_uint s;
               ]))

let hash signed = Keccak.hash (encode signed)

(* Decoding helpers. *)

let expect_list what = function
  | Rlp.List values -> Ok values
  | Rlp.String _ -> Error (Expected_list what)

let expect_string what = function
  | Rlp.String value -> Ok value
  | Rlp.List _ -> Error (Expected_string what)

let expect_fields kind expected values =
  if List.length values <> expected then
    Error (Wrong_field_count { kind; expected; actual = List.length values })
  else Ok values

let decode_uint what value =
  let* bytes = expect_string what value in
  let length = String.length bytes in
  if length > 32 then Error (Integer_too_large what)
  else if length > 0 && bytes.[0] = '\000' then Error (Invalid_integer what)
  else
    let padded = String.make (32 - length) '\000' ^ bytes in
    Ok (Internal.ok (U256.of_be_bytes padded))

let decode_uint64 what value =
  let* number = decode_uint what value in
  if Z.compare (U256.to_z number) two_64 >= 0 then
    Error (Integer_too_large what)
  else Ok number

let decode_address what value =
  let* bytes = expect_string what value in
  match bytes with
  | "" -> Ok None
  | bytes when String.length bytes = 20 ->
      Ok (Some (Internal.ok (Address.of_bytes bytes)))
  | _ -> Error (Invalid_address what)

let decode_access_list value =
  let* entries = expect_list "access list" value in
  map_result
    (fun entry ->
      let* fields = expect_list "access list entry" entry in
      let* fields = expect_fields "access list entry" 2 fields in
      match fields with
      | [ address; keys ] ->
          let* address = decode_address "access list" address in
          let* address =
            match address with
            | Some address -> Ok address
            | None -> Error (Invalid_address "access list")
          in
          let* keys = expect_list "storage keys" keys in
          let* storage_keys =
            map_result
              (fun key ->
                let* bytes = expect_string "storage key" key in
                if String.length bytes <> 32 then Error Invalid_storage_key
                else Ok (Internal.ok (Hash.of_bytes bytes)))
              keys
          in
          Ok { address; storage_keys }
      | _ ->
          Error
            (Wrong_field_count
               {
                 kind = "access list entry";
                 expected = 2;
                 actual = List.length fields;
               }))
    entries

let decode_parity value =
  let* number = decode_uint "y parity" value in
  if U256.equal number zero then Ok Signature.Even
  else if U256.equal number one then Ok Signature.Odd
  else Error (Invalid_y_parity number)

let decode_signature parity r_value s_value =
  let* r = decode_uint "r" r_value in
  let* s = decode_uint "s" s_value in
  match Signature.of_r_s ~r ~s ~parity with
  | Error error -> Error (Invalid_signature error)
  | Ok signature ->
      if Signature.is_low_s signature then Ok signature else Error High_s

let decode_authorization value =
  let* fields = expect_list "authorization" value in
  let* fields = expect_fields "authorization" 6 fields in
  match fields with
  | [ chain_id; address; nonce; parity; r; s ] ->
      let* chain_id = decode_uint "authorization chain id" chain_id in
      let* address = decode_address "authorization" address in
      let* address =
        match address with
        | Some address -> Ok address
        | None -> Error (Invalid_address "authorization")
      in
      let* nonce = decode_uint64 "authorization nonce" nonce in
      let* parity = decode_parity parity in
      let+ signature = decode_signature parity r s in
      { chain_id; address; nonce; signature }
  | _ ->
      Error
        (Wrong_field_count
           { kind = "authorization"; expected = 6; actual = List.length fields })

let decode_authorization_list value =
  let* values = expect_list "authorization list" value in
  map_result decode_authorization values

let decode_blob_hashes value =
  let* values = expect_list "blob versioned hashes" value in
  let* hashes =
    map_result
      (fun value ->
        let* bytes = expect_string "blob versioned hash" value in
        if String.length bytes <> 32 then
          Error (Invalid_blob_hash_length (String.length bytes))
        else Ok (Internal.ok (Hash.of_bytes bytes)))
      values
  in
  if hashes = [] then Error Empty_blob_hashes
  else
    let* () =
      List.mapi
        (fun index hash ->
          if (Hash.to_bytes hash).[0] <> '\001' then
            Error (Invalid_blob_hash index)
          else Ok ())
        hashes
      |> List.fold_left
           (fun result next ->
             let* () = result in
             next)
           (Ok ())
    in
    Ok hashes

let decode_legacy value =
  let* fields = expect_list "legacy transaction" value in
  let* fields = expect_fields "legacy transaction" 9 fields in
  match fields with
  | [ nonce; gas_price; gas; to_; value; data; v; r; s ] ->
      let* nonce = decode_uint64 "nonce" nonce in
      let* gas_price = decode_uint "gas price" gas_price in
      let* gas = decode_uint64 "gas" gas in
      let* to_ = decode_address "to" to_ in
      let* value = decode_uint "value" value in
      let* data = expect_string "data" data in
      let* v = decode_uint "v" v in
      let v_z = U256.to_z v in
      let* chain_id, parity =
        if Z.equal v_z (Z.of_int 27) then Ok (None, Signature.Even)
        else if Z.equal v_z (Z.of_int 28) then Ok (None, Signature.Odd)
        else if Z.compare v_z (Z.of_int 35) >= 0 then
          let adjusted = Z.sub v_z (Z.of_int 35) in
          let parity =
            if Z.equal (Z.erem adjusted (Z.of_int 2)) Z.zero then Signature.Even
            else Signature.Odd
          in
          let chain_id = Z.div adjusted (Z.of_int 2) in
          if Z.equal chain_id Z.zero then Error Invalid_chain_id
          else Ok (Some (Internal.ok (U256.of_z chain_id)), parity)
        else Error (Invalid_v v)
      in
      let* signature = decode_signature parity r s in
      let transaction = { chain_id; nonce; gas_price; gas; to_; value; data } in
      attach_decoded (Legacy transaction) signature
  | _ ->
      Error
        (Wrong_field_count
           {
             kind = "legacy transaction";
             expected = 9;
             actual = List.length fields;
           })

let typed_field_count = function
  | 0x01 -> Some 11
  | 0x02 -> Some 12
  | 0x03 -> Some 14
  | 0x04 -> Some 13
  | _ -> None

let decode_typed kind type_byte value =
  let* expected =
    match typed_field_count type_byte with
    | Some expected -> Ok expected
    | None -> Error (Unsupported_type type_byte)
  in
  let* fields = expect_list kind value in
  let* fields = expect_fields kind expected fields in
  match List.rev fields with
  | s :: r :: parity :: reversed_fields ->
      let fields = List.rev reversed_fields in
      let* parity = decode_parity parity in
      let* signature = decode_signature parity r s in
      let* transaction =
        match (type_byte, fields) with
        | ( 0x01,
            [ chain_id; nonce; gas_price; gas; to_; value; data; access_list ] )
          ->
            let+ chain_id = decode_uint "chain id" chain_id
            and+ nonce = decode_uint64 "nonce" nonce
            and+ gas_price = decode_uint "gas price" gas_price
            and+ gas = decode_uint64 "gas" gas
            and+ to_ = decode_address "to" to_
            and+ value = decode_uint "value" value
            and+ data = expect_string "data" data
            and+ access_list = decode_access_list access_list in
            Eip2930
              { chain_id; nonce; gas_price; gas; to_; value; data; access_list }
        | ( 0x02,
            [
              chain_id;
              nonce;
              priority;
              max_fee;
              gas;
              to_;
              value;
              data;
              access_list;
            ] ) ->
            let+ chain_id = decode_uint "chain id" chain_id
            and+ nonce = decode_uint64 "nonce" nonce
            and+ max_priority_fee_per_gas =
              decode_uint "max priority fee per gas" priority
            and+ max_fee_per_gas = decode_uint "max fee per gas" max_fee
            and+ gas = decode_uint64 "gas" gas
            and+ to_ = decode_address "to" to_
            and+ value = decode_uint "value" value
            and+ data = expect_string "data" data
            and+ access_list = decode_access_list access_list in
            Eip1559
              {
                chain_id;
                nonce;
                max_priority_fee_per_gas;
                max_fee_per_gas;
                gas;
                to_;
                value;
                data;
                access_list;
              }
        | ( 0x03,
            [
              chain_id;
              nonce;
              priority;
              max_fee;
              gas;
              to_;
              value;
              data;
              access_list;
              blob_fee;
              blob_hashes;
            ] ) ->
            let* chain_id = decode_uint "chain id" chain_id in
            let* nonce = decode_uint64 "nonce" nonce in
            let* max_priority_fee_per_gas =
              decode_uint "max priority fee per gas" priority
            in
            let* max_fee_per_gas = decode_uint "max fee per gas" max_fee in
            let* gas = decode_uint64 "gas" gas in
            let* to_ =
              let* address = decode_address "to" to_ in
              match address with
              | Some address -> Ok address
              | None -> Error (Missing_to "type-3")
            in
            let+ value = decode_uint "value" value
            and+ data = expect_string "data" data
            and+ access_list = decode_access_list access_list
            and+ max_fee_per_blob_gas =
              decode_uint "max fee per blob gas" blob_fee
            and+ blob_versioned_hashes = decode_blob_hashes blob_hashes in
            Eip4844
              {
                chain_id;
                nonce;
                max_priority_fee_per_gas;
                max_fee_per_gas;
                gas;
                to_;
                value;
                data;
                access_list;
                max_fee_per_blob_gas;
                blob_versioned_hashes;
              }
        | ( 0x04,
            [
              chain_id;
              nonce;
              priority;
              max_fee;
              gas;
              to_;
              value;
              data;
              access_list;
              authorizations;
            ] ) ->
            let* chain_id = decode_uint "chain id" chain_id in
            let* nonce = decode_uint64 "nonce" nonce in
            let* max_priority_fee_per_gas =
              decode_uint "max priority fee per gas" priority
            in
            let* max_fee_per_gas = decode_uint "max fee per gas" max_fee in
            let* gas = decode_uint64 "gas" gas in
            let* to_ =
              let* address = decode_address "to" to_ in
              match address with
              | Some address -> Ok address
              | None -> Error (Missing_to "type-4")
            in
            let+ value = decode_uint "value" value
            and+ data = expect_string "data" data
            and+ access_list = decode_access_list access_list
            and+ authorization_list =
              decode_authorization_list authorizations
            in
            Eip7702
              {
                chain_id;
                nonce;
                max_priority_fee_per_gas;
                max_fee_per_gas;
                gas;
                to_;
                value;
                data;
                access_list;
                authorization_list;
              }
        | _ ->
            Error
              (Wrong_field_count { kind; expected; actual = List.length fields })
      in
      attach_decoded transaction signature
  | _ ->
      Error (Wrong_field_count { kind; expected; actual = List.length fields })

let decode ?(limits = Rlp.default_limits) input =
  if String.length input = 0 then Error Empty_transaction
  else
    let byte = Char.code input.[0] in
    if byte >= 0xc0 then
      match Rlp.decode ~limits input with
      | Error error -> Error (Rlp error)
      | Ok value -> decode_legacy value
    else if byte >= 0x01 && byte <= 0x04 then
      let payload = String.sub input 1 (String.length input - 1) in
      match Rlp.decode ~limits payload with
      | Error error -> Error (Rlp error)
      | Ok value -> decode_typed "typed transaction" byte value
    else if byte >= 0x80 && byte <= 0xbf then
      Error (Expected_list "transaction")
    else Error (Unsupported_type byte)

let sender signed =
  match signing_hash (unsigned signed) with
  | Error error -> Error error
  | Ok digest -> (
      match Signature.recover_address digest (signature signed) with
      | Ok address -> Ok address
      | Error error -> Error (Invalid_signature error))

let chain_id signed =
  match unsigned signed with
  | Legacy transaction -> transaction.chain_id
  | Eip2930 transaction -> Some transaction.chain_id
  | Eip1559 transaction -> Some transaction.chain_id
  | Eip4844 transaction -> Some transaction.chain_id
  | Eip7702 transaction -> Some transaction.chain_id

let equal_access (left : access) (right : access) =
  Address.equal left.address right.address
  && List.equal Hash.equal left.storage_keys right.storage_keys

let equal_authorization (left : authorization) (right : authorization) =
  U256.equal left.chain_id right.chain_id
  && Address.equal left.address right.address
  && U256.equal left.nonce right.nonce
  && Signature.equal left.signature right.signature

let equal_legacy (left : legacy) (right : legacy) =
  Option.equal U256.equal left.chain_id right.chain_id
  && U256.equal left.nonce right.nonce
  && U256.equal left.gas_price right.gas_price
  && U256.equal left.gas right.gas
  && Option.equal Address.equal left.to_ right.to_
  && U256.equal left.value right.value
  && String.equal left.data right.data

let equal_eip2930 (left : eip2930) (right : eip2930) =
  U256.equal left.chain_id right.chain_id
  && U256.equal left.nonce right.nonce
  && U256.equal left.gas_price right.gas_price
  && U256.equal left.gas right.gas
  && Option.equal Address.equal left.to_ right.to_
  && U256.equal left.value right.value
  && String.equal left.data right.data
  && List.equal equal_access left.access_list right.access_list

let equal_eip1559 (left : eip1559) (right : eip1559) =
  U256.equal left.chain_id right.chain_id
  && U256.equal left.nonce right.nonce
  && U256.equal left.max_priority_fee_per_gas right.max_priority_fee_per_gas
  && U256.equal left.max_fee_per_gas right.max_fee_per_gas
  && U256.equal left.gas right.gas
  && Option.equal Address.equal left.to_ right.to_
  && U256.equal left.value right.value
  && String.equal left.data right.data
  && List.equal equal_access left.access_list right.access_list

let equal_eip4844 (left : eip4844) (right : eip4844) =
  U256.equal left.chain_id right.chain_id
  && U256.equal left.nonce right.nonce
  && U256.equal left.max_priority_fee_per_gas right.max_priority_fee_per_gas
  && U256.equal left.max_fee_per_gas right.max_fee_per_gas
  && U256.equal left.gas right.gas
  && Address.equal left.to_ right.to_
  && U256.equal left.value right.value
  && String.equal left.data right.data
  && List.equal equal_access left.access_list right.access_list
  && U256.equal left.max_fee_per_blob_gas right.max_fee_per_blob_gas
  && List.equal Hash.equal left.blob_versioned_hashes
       right.blob_versioned_hashes

let equal_eip7702 (left : eip7702) (right : eip7702) =
  U256.equal left.chain_id right.chain_id
  && U256.equal left.nonce right.nonce
  && U256.equal left.max_priority_fee_per_gas right.max_priority_fee_per_gas
  && U256.equal left.max_fee_per_gas right.max_fee_per_gas
  && U256.equal left.gas right.gas
  && Address.equal left.to_ right.to_
  && U256.equal left.value right.value
  && String.equal left.data right.data
  && List.equal equal_access left.access_list right.access_list
  && List.equal equal_authorization left.authorization_list
       right.authorization_list

let equal_unsigned (left : unsigned) (right : unsigned) =
  match (left, right) with
  | Legacy left, Legacy right -> equal_legacy left right
  | Eip2930 left, Eip2930 right -> equal_eip2930 left right
  | Eip1559 left, Eip1559 right -> equal_eip1559 left right
  | Eip4844 left, Eip4844 right -> equal_eip4844 left right
  | Eip7702 left, Eip7702 right -> equal_eip7702 left right
  | _ -> false

let equal_signed (left : signed) (right : signed) =
  equal_unsigned left.unsigned right.unsigned
  && Signature.equal left.signature right.signature

let pp_access ppf (access : access) =
  Format.fprintf ppf "%a with %d storage key(s)" Address.pp access.address
    (List.length access.storage_keys)

let pp_authorization ppf (authorization : authorization) =
  Format.fprintf ppf "chain=%a authority=%a nonce=%a signature=%a" U256.pp
    authorization.chain_id Address.pp authorization.address U256.pp
    authorization.nonce Signature.pp authorization.signature

let pp_unsigned ppf (transaction : unsigned) =
  match transaction with
  | Legacy transaction ->
      Format.fprintf ppf
        "legacy chain=%a nonce=%a gas_price=%a gas=%a to=%a value=%a data=%d \
         bytes"
        (Format.pp_print_option U256.pp)
        transaction.chain_id U256.pp transaction.nonce U256.pp
        transaction.gas_price U256.pp transaction.gas
        (Format.pp_print_option Address.pp)
        transaction.to_ U256.pp transaction.value
        (String.length transaction.data)
  | Eip2930 transaction ->
      Format.fprintf ppf
        "eip2930 chain=%a nonce=%a gas_price=%a gas=%a to=%a value=%a data=%d \
         bytes access_list=[%a]"
        U256.pp transaction.chain_id U256.pp transaction.nonce U256.pp
        transaction.gas_price U256.pp transaction.gas
        (Format.pp_print_option Address.pp)
        transaction.to_ U256.pp transaction.value
        (String.length transaction.data)
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf "; ")
           pp_access)
        transaction.access_list
  | Eip1559 transaction ->
      Format.fprintf ppf
        "eip1559 chain=%a nonce=%a priority_fee=%a max_fee=%a gas=%a to=%a \
         value=%a data=%d bytes access_list=[%a]"
        U256.pp transaction.chain_id U256.pp transaction.nonce U256.pp
        transaction.max_priority_fee_per_gas U256.pp transaction.max_fee_per_gas
        U256.pp transaction.gas
        (Format.pp_print_option Address.pp)
        transaction.to_ U256.pp transaction.value
        (String.length transaction.data)
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf "; ")
           pp_access)
        transaction.access_list
  | Eip4844 transaction ->
      Format.fprintf ppf
        "eip4844 chain=%a nonce=%a priority_fee=%a max_fee=%a gas=%a to=%a \
         value=%a data=%d bytes blob_fee=%a blobs=%d"
        U256.pp transaction.chain_id U256.pp transaction.nonce U256.pp
        transaction.max_priority_fee_per_gas U256.pp transaction.max_fee_per_gas
        U256.pp transaction.gas Address.pp transaction.to_ U256.pp
        transaction.value
        (String.length transaction.data)
        U256.pp transaction.max_fee_per_blob_gas
        (List.length transaction.blob_versioned_hashes)
  | Eip7702 transaction ->
      Format.fprintf ppf
        "eip7702 chain=%a nonce=%a priority_fee=%a max_fee=%a gas=%a to=%a \
         value=%a data=%d bytes authorizations=[%a]"
        U256.pp transaction.chain_id U256.pp transaction.nonce U256.pp
        transaction.max_priority_fee_per_gas U256.pp transaction.max_fee_per_gas
        U256.pp transaction.gas Address.pp transaction.to_ U256.pp
        transaction.value
        (String.length transaction.data)
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf "; ")
           pp_authorization)
        transaction.authorization_list

let pp_signed ppf (transaction : signed) =
  Format.fprintf ppf "%a signature=%a" pp_unsigned transaction.unsigned
    Signature.pp transaction.signature

(* EIP-7702 authorizations. *)

let authorization_hash ~chain_id ~address ~nonce =
  if Z.compare (U256.to_z nonce) (Z.pred two_64) >= 0 then
    Error Authorization_nonce_too_large
  else
    Ok
      (Keccak.hash
         ("\005"
         ^ Rlp.encode
             (Rlp.List
                [
                  rlp_uint chain_id;
                  Rlp.String (Address.to_bytes address);
                  rlp_uint nonce;
                ])))

let sign_authorization ~secret_key ~chain_id ~address ~nonce =
  match authorization_hash ~chain_id ~address ~nonce with
  | Error error -> Error error
  | Ok digest ->
      let signature = Signature.sign secret_key digest in
      Ok ({ chain_id; address; nonce; signature } : authorization)

let authorization_signer (authorization : authorization) =
  match
    authorization_hash ~chain_id:authorization.chain_id
      ~address:authorization.address ~nonce:authorization.nonce
  with
  | Error error -> Error error
  | Ok digest -> (
      match Signature.recover_address digest authorization.signature with
      | Ok address -> Ok address
      | Error error -> Error (Invalid_signature error))
