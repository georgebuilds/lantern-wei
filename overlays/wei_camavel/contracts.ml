module Wire = Camavel_shared.Contract.Wire
module Contract = Camavel_shared.Contract

let fixture_dir = "wei"

let parse_canonical parse encode text =
  match parse text with
  | Error message -> Error message
  | Ok value ->
      let canonical = encode value in
      if String.equal canonical text then Ok value
      else Error (Printf.sprintf "Expected canonical %s, got %S" canonical text)

let address =
  Contract.custom ~name:"WeiAddress"
    ~ts_declaration:"export type WeiAddress = `0x${string}`;"
    ~fixture:(Filename.concat fixture_dir "address.json")
    ~to_wire:(fun value -> Wire.String (Wei.Address.to_checksum value))
    ~of_wire:(function
      | Wire.String text ->
          parse_canonical
            (fun raw ->
              match Wei.Address.of_string raw with
              | Ok value -> Ok value
              | Error error ->
                  Error (Format.asprintf "%a" Wei.Address.pp_error error))
            Wei.Address.to_checksum text
      | _ -> Error "Expected an EIP-55 address string")
    ~equal:Wei.Address.equal

let hash =
  Contract.custom ~name:"WeiHash"
    ~ts_declaration:"export type WeiHash = `0x${string}`;"
    ~fixture:(Filename.concat fixture_dir "hash.json")
    ~to_wire:(fun value -> Wire.String (Wei.Hash.to_hex value))
    ~of_wire:(function
      | Wire.String text ->
          parse_canonical
            (fun raw ->
              match Wei.Hash.of_hex raw with
              | Ok value -> Ok value
              | Error error ->
                  Error (Format.asprintf "%a" Wei.Hash.pp_error error))
            Wei.Hash.to_hex text
      | _ -> Error "Expected a 32-byte hexadecimal hash string")
    ~equal:Wei.Hash.equal

let uint256 =
  Contract.custom ~name:"WeiUint256"
    ~ts_declaration:"export type WeiUint256 = string;"
    ~fixture:(Filename.concat fixture_dir "uint256.json")
    ~to_wire:(fun value -> Wire.String (Wei.U256.to_string value))
    ~of_wire:(function
      | Wire.String text ->
          parse_canonical
            (fun raw ->
              match Wei.U256.of_string raw with
              | Ok value -> Ok value
              | Error `Invalid -> Error "Expected a decimal uint256 string"
              | Error `Out_of_range -> Error "uint256 value is out of range")
            Wei.U256.to_string text
      | _ -> Error "Expected a decimal uint256 string")
    ~equal:Wei.U256.equal
