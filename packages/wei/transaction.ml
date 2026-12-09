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

exception Invalid of error

let invalid error = raise (Invalid error)
let two_64 = Z.shift_left Z.one 64
let zero = U256.zero
let one = U256.one
let int_to_u256 value = U256.of_int value |> Result.get_ok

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
  if Z.compare (U256.to_z value) two_64 >= 0 then
    invalid (Integer_too_large what)

(* EIP-2681 caps an account nonce at 2^64 - 1, and a transaction with nonce
   2^64 - 1 is invalid because executing it would overflow the account nonce. *)
let validate_nonce value =
  if Z.compare (U256.to_z value) (Z.pred two_64) >= 0 then
    invalid (Integer_too_large "nonce")

let validate_chain_id value =
  if U256.equal value zero then invalid Invalid_chain_id

let validate_fee_relation max_priority max_fee =
  if U256.compare max_priority max_fee > 0 then
    invalid Priority_fee_above_max_fee

let validate_legacy_chain_id = function
  | None -> ()
  | Some chain_id ->
      validate_chain_id chain_id;
      (* 2 * chain_id + 36 must fit in a uint256 v value. 2^255 leaves ample
         room and is far above every assigned chain id. *)
      if Z.compare (U256.to_z chain_id) (Z.shift_left Z.one 255) >= 0 then
        invalid Chain_id_too_large

let validate_common nonce gas =
  validate_nonce nonce;
  validate_uint64 "gas" gas

let check_unsigned = function
  | Legacy transaction ->
      validate_common transaction.nonce transaction.gas;
      validate_legacy_chain_id transaction.chain_id
  | Eip2930 transaction ->
      validate_common transaction.nonce transaction.gas;
      validate_chain_id transaction.chain_id
  | Eip1559 transaction ->
      validate_common transaction.nonce transaction.gas;
      validate_chain_id transaction.chain_id;
      validate_fee_relation transaction.max_priority_fee_per_gas
        transaction.max_fee_per_gas
  | Eip4844 transaction ->
      validate_common transaction.nonce transaction.gas;
      validate_chain_id transaction.chain_id;
      validate_fee_relation transaction.max_priority_fee_per_gas
        transaction.max_fee_per_gas;
      if transaction.blob_versioned_hashes = [] then invalid Empty_blob_hashes;
      List.iteri
        (fun index hash ->
          if (Hash.to_bytes hash).[0] <> '\001' then
            invalid (Invalid_blob_hash index))
        transaction.blob_versioned_hashes
  | Eip7702 transaction ->
      validate_common transaction.nonce transaction.gas;
      validate_chain_id transaction.chain_id;
      validate_fee_relation transaction.max_priority_fee_per_gas
        transaction.max_fee_per_gas;
      if transaction.authorization_list = [] then
        invalid Empty_authorization_list;
      List.iter
        (fun (authorization : authorization) ->
          if Z.compare (U256.to_z authorization.nonce) (Z.pred two_64) >= 0 then
            invalid Authorization_nonce_too_large;
          if not (Signature.is_low_s authorization.signature) then
            invalid High_s)
        transaction.authorization_list

let validate transaction =
  try
    check_unsigned transaction;
    Ok ()
  with Invalid error -> Error error

let unsigned signed = signed.unsigned
let signature signed = signed.signature

let sign_with unsigned signature =
  match validate unsigned with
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
  | Rlp.List values -> values
  | Rlp.String _ -> invalid (Expected_list what)

let expect_string what = function
  | Rlp.String value -> value
  | Rlp.List _ -> invalid (Expected_string what)

let expect_fields kind expected values =
  if List.length values <> expected then
    invalid (Wrong_field_count { kind; expected; actual = List.length values });
  values

let decode_uint what value =
  let bytes = expect_string what value in
  let length = String.length bytes in
  if length > 32 then invalid (Integer_too_large what)
  else if length > 0 && bytes.[0] = '\000' then invalid (Invalid_integer what)
  else
    let padded = String.make (32 - length) '\000' ^ bytes in
    U256.of_be_bytes padded |> Result.get_ok

let decode_uint64 what value =
  let number = decode_uint what value in
  if Z.compare (U256.to_z number) two_64 >= 0 then
    invalid (Integer_too_large what);
  number

let decode_address what value =
  match expect_string what value with
  | "" -> None
  | bytes when String.length bytes = 20 ->
      Some (Address.of_bytes bytes |> Result.get_ok)
  | _ -> invalid (Invalid_address what)

let decode_access_list value =
  expect_list "access list" value
  |> List.map (fun entry ->
      match
        expect_fields "access list entry" 2
          (expect_list "access list entry" entry)
      with
      | [ address; keys ] -> (
          match decode_address "access list" address with
          | Some address ->
              let storage_keys =
                expect_list "storage keys" keys
                |> List.map (fun key ->
                    let bytes = expect_string "storage key" key in
                    if String.length bytes <> 32 then
                      invalid Invalid_storage_key;
                    Hash.of_bytes bytes |> Result.get_ok)
              in
              { address; storage_keys }
          | None -> invalid (Invalid_address "access list"))
      | _ -> assert false)

let decode_parity value =
  let number = decode_uint "y parity" value in
  if U256.equal number zero then Signature.Even
  else if U256.equal number one then Signature.Odd
  else invalid (Invalid_y_parity number)

let decode_signature parity r_value s_value =
  let r = decode_uint "r" r_value in
  let s = decode_uint "s" s_value in
  match Signature.of_r_s ~r ~s ~parity with
  | Error error -> invalid (Invalid_signature error)
  | Ok signature ->
      if Signature.is_low_s signature then signature else invalid High_s

let decode_authorization value =
  match expect_fields "authorization" 6 (expect_list "authorization" value) with
  | [ chain_id; address; nonce; parity; r; s ] ->
      let chain_id = decode_uint "authorization chain id" chain_id in
      let address =
        match decode_address "authorization" address with
        | Some address -> address
        | None -> invalid (Invalid_address "authorization")
      in
      let nonce = decode_uint64 "authorization nonce" nonce in
      let signature = decode_signature (decode_parity parity) r s in
      ({ chain_id; address; nonce; signature } : authorization)
  | _ -> assert false

let decode_authorization_list value =
  expect_list "authorization list" value |> List.map decode_authorization

let decode_blob_hashes value =
  let hashes =
    expect_list "blob versioned hashes" value
    |> List.map (fun value ->
        let bytes = expect_string "blob versioned hash" value in
        if String.length bytes <> 32 then
          invalid (Invalid_blob_hash_length (String.length bytes));
        Hash.of_bytes bytes |> Result.get_ok)
  in
  if hashes = [] then invalid Empty_blob_hashes;
  List.iteri
    (fun index hash ->
      if (Hash.to_bytes hash).[0] <> '\001' then
        invalid (Invalid_blob_hash index))
    hashes;
  hashes

let decode_legacy value =
  let fields =
    expect_fields "legacy transaction" 9
      (expect_list "legacy transaction" value)
  in
  match fields with
  | [ nonce; gas_price; gas; to_; value; data; v; r; s ] -> (
      let nonce = decode_uint64 "nonce" nonce in
      let gas_price = decode_uint "gas price" gas_price in
      let gas = decode_uint64 "gas" gas in
      let to_ = decode_address "to" to_ in
      let value = decode_uint "value" value in
      let data = expect_string "data" data in
      let v = decode_uint "v" v in
      let v_z = U256.to_z v in
      let chain_id, parity =
        if Z.equal v_z (Z.of_int 27) then (None, Signature.Even)
        else if Z.equal v_z (Z.of_int 28) then (None, Signature.Odd)
        else if Z.compare v_z (Z.of_int 35) >= 0 then (
          let adjusted = Z.sub v_z (Z.of_int 35) in
          let parity =
            if Z.equal (Z.erem adjusted (Z.of_int 2)) Z.zero then Signature.Even
            else Signature.Odd
          in
          let chain_id = Z.div adjusted (Z.of_int 2) in
          if Z.equal chain_id Z.zero then invalid Invalid_chain_id;
          (Some (U256.of_z chain_id |> Result.get_ok), parity))
        else invalid (Invalid_v v)
      in
      let signature = decode_signature parity r s in
      let transaction = { chain_id; nonce; gas_price; gas; to_; value; data } in
      match sign_with (Legacy transaction) signature with
      | Ok signed -> signed
      | Error error -> invalid error)
  | _ -> assert false

let typed_field_count = function
  | 0x01 -> 11
  | 0x02 -> 12
  | 0x03 -> 14
  | 0x04 -> 13
  | _ -> assert false

let decode_typed kind type_byte value =
  let expected = typed_field_count type_byte in
  let fields = expect_fields kind expected (expect_list kind value) in
  match List.rev fields with
  | s :: r :: parity :: reversed_fields -> (
      let fields = List.rev reversed_fields in
      let signature = decode_signature (decode_parity parity) r s in
      let transaction =
        match (type_byte, fields) with
        | ( 0x01,
            [ chain_id; nonce; gas_price; gas; to_; value; data; access_list ] )
          ->
            Eip2930
              {
                chain_id = decode_uint "chain id" chain_id;
                nonce = decode_uint64 "nonce" nonce;
                gas_price = decode_uint "gas price" gas_price;
                gas = decode_uint64 "gas" gas;
                to_ = decode_address "to" to_;
                value = decode_uint "value" value;
                data = expect_string "data" data;
                access_list = decode_access_list access_list;
              }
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
            Eip1559
              {
                chain_id = decode_uint "chain id" chain_id;
                nonce = decode_uint64 "nonce" nonce;
                max_priority_fee_per_gas =
                  decode_uint "max priority fee per gas" priority;
                max_fee_per_gas = decode_uint "max fee per gas" max_fee;
                gas = decode_uint64 "gas" gas;
                to_ = decode_address "to" to_;
                value = decode_uint "value" value;
                data = expect_string "data" data;
                access_list = decode_access_list access_list;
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
            let chain_id = decode_uint "chain id" chain_id in
            let nonce = decode_uint64 "nonce" nonce in
            let max_priority_fee_per_gas =
              decode_uint "max priority fee per gas" priority
            in
            let max_fee_per_gas = decode_uint "max fee per gas" max_fee in
            let gas = decode_uint64 "gas" gas in
            let to_ =
              match decode_address "to" to_ with
              | Some address -> address
              | None -> invalid (Missing_to "type-3")
            in
            Eip4844
              {
                chain_id;
                nonce;
                max_priority_fee_per_gas;
                max_fee_per_gas;
                gas;
                to_;
                value = decode_uint "value" value;
                data = expect_string "data" data;
                access_list = decode_access_list access_list;
                max_fee_per_blob_gas =
                  decode_uint "max fee per blob gas" blob_fee;
                blob_versioned_hashes = decode_blob_hashes blob_hashes;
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
            let chain_id = decode_uint "chain id" chain_id in
            let nonce = decode_uint64 "nonce" nonce in
            let max_priority_fee_per_gas =
              decode_uint "max priority fee per gas" priority
            in
            let max_fee_per_gas = decode_uint "max fee per gas" max_fee in
            let gas = decode_uint64 "gas" gas in
            let to_ =
              match decode_address "to" to_ with
              | Some address -> address
              | None -> invalid (Missing_to "type-4")
            in
            Eip7702
              {
                chain_id;
                nonce;
                max_priority_fee_per_gas;
                max_fee_per_gas;
                gas;
                to_;
                value = decode_uint "value" value;
                data = expect_string "data" data;
                access_list = decode_access_list access_list;
                authorization_list = decode_authorization_list authorizations;
              }
        | _ ->
            invalid
              (Wrong_field_count { kind; expected; actual = List.length fields })
      in
      match sign_with transaction signature with
      | Ok signed -> signed
      | Error error -> invalid error)
  | _ ->
      invalid
        (Wrong_field_count { kind; expected; actual = List.length fields })

let decode ?(limits = Rlp.default_limits) input =
  if String.length input = 0 then Error Empty_transaction
  else
    let byte = Char.code input.[0] in
    try
      if byte >= 0xc0 then
        match Rlp.decode ~limits input with
        | Error error -> Error (Rlp error)
        | Ok value -> Ok (decode_legacy value)
      else if byte >= 0x01 && byte <= 0x04 then
        let payload = String.sub input 1 (String.length input - 1) in
        match Rlp.decode ~limits payload with
        | Error error -> Error (Rlp error)
        | Ok value -> Ok (decode_typed "typed transaction" byte value)
      else if byte >= 0x80 && byte <= 0xbf then
        Error (Expected_list "transaction")
      else Error (Unsupported_type byte)
    with Invalid error -> Error error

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
