open Wei

type t = {
  abi : Abi_json.contract;
  json : Yojson.Safe.t;
  source : string;
  label : string;
}

let contract_label source = Some source.label

let read_file path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let length = in_channel_length channel in
        if length > 16 * 1024 * 1024 then
          Error
            (Bindgen_error.Io
               {
                 path;
                 message =
                   "the file is larger than the 16 MiB generator input limit";
               })
        else Ok (really_input_string channel length))
  with Sys_error message -> Error (Bindgen_error.Io { path; message })

let parse_json path text =
  match Yojson.Safe.from_string text with
  | json -> Ok json
  | exception Yojson.Json_error message ->
      Error (Bindgen_error.Json { path; message })

let member name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_member name json =
  match member name json with Some (`String value) -> Some value | _ -> None

let parse_abi path json =
  match Abi_json.of_json json with
  | Ok abi -> Ok abi
  | Error error -> Error (Bindgen_error.Abi { path; error })

let abi_array path = function
  | `String text -> (
      match parse_json path text with
      | Error _ as error -> error
      | Ok json -> (
          match json with
          | `List _ -> Ok json
          | _ ->
              Error
                (Bindgen_error.Shape
                   { path; message = "the abi string is not a JSON array" })))
  | `List _ as json -> Ok json
  | _ ->
      Error
        (Bindgen_error.Shape
           { path; message = "the abi member is not a JSON array" })

let make ~source ~label json =
  match parse_abi source json with
  | Error _ as error -> error
  | Ok abi -> Ok { abi; json; source; label }

let of_artifact path artifact =
  match member "abi" artifact with
  | None ->
      Error
        (Bindgen_error.Shape
           { path; message = "the artifact has no abi member" })
  | Some abi_json -> (
      match abi_array path abi_json with
      | Error _ as error -> error
      | Ok json ->
          let label =
            Option.value
              (string_member "contractName" artifact)
              ~default:"contract"
          in
          make ~source:path ~label json)

type solc_contract = { qualified : string; abi : Yojson.Safe.t }

let solc_contracts path = function
  | `Assoc files ->
      let rec add_contracts acc = function
        | [] -> Ok acc
        | (contract_name, contract_json) :: rest -> (
            match member "abi" contract_json with
            | None -> add_contracts acc rest
            | Some abi ->
                add_contracts ({ qualified = contract_name; abi } :: acc) rest)
      in
      let rec add_file acc = function
        | [] -> Ok (List.rev acc)
        | (file_name, contracts) :: rest -> (
            match contracts with
            | `Assoc entries -> (
                match add_contracts [] entries with
                | Error _ as error -> error
                | Ok contracts ->
                    let qualified =
                      List.map
                        (fun item ->
                          {
                            item with
                            qualified = file_name ^ ":" ^ item.qualified;
                          })
                        contracts
                    in
                    add_file (List.rev_append qualified acc) rest)
            | _ ->
                Error
                  (Bindgen_error.Shape
                     {
                       path;
                       message =
                         Printf.sprintf
                           "contracts[%s] is not an object of contract entries"
                           file_name;
                     }))
      in
      add_file [] files
  | _ ->
      Error
        (Bindgen_error.Shape
           { path; message = "contracts is not a JSON object" })

let select_contract path ~contract contracts =
  let name_of qualified =
    match String.rindex_opt qualified ':' with
    | Some index ->
        String.sub qualified (index + 1) (String.length qualified - index - 1)
    | None -> qualified
  in
  let matches =
    match contract with
    | None -> contracts
    | Some wanted ->
        let qualified_match =
          List.filter (fun item -> String.equal item.qualified wanted) contracts
        in
        if qualified_match <> [] then qualified_match
        else
          List.filter
            (fun item -> String.equal (name_of item.qualified) wanted)
            contracts
  in
  match matches with
  | [ selected ] -> Ok selected
  | [] ->
      let names = List.map (fun item -> item.qualified) contracts in
      Error
        (Bindgen_error.Shape
           {
             path;
             message =
               Printf.sprintf "no contract matches %S; the file contains %s"
                 (Option.value contract ~default:"")
                 (match names with
                 | [] -> "no contracts with an abi"
                 | names -> String.concat ", " names);
           })
  | selected ->
      let names = List.map (fun item -> item.qualified) selected in
      Error
        (Bindgen_error.Shape
           {
             path;
             message =
               Printf.sprintf
                 "the contract name %S is ambiguous; qualify it as \
                  <file>:<name>. Candidates: %s"
                 (Option.value contract ~default:"")
                 (String.concat ", " names);
           })

let of_solc_standard ~contract path json =
  match member "contracts" json with
  | None ->
      Error
        (Bindgen_error.Shape
           {
             path;
             message =
               "the JSON object has neither an abi member nor a contracts \
                member";
           })
  | Some contracts_json -> (
      match solc_contracts path contracts_json with
      | Error _ as error -> error
      | Ok contracts -> (
          match select_contract path ~contract contracts with
          | Error _ as error -> error
          | Ok selected -> (
              match abi_array path selected.abi with
              | Error _ as error -> error
              | Ok json -> make ~source:path ~label:selected.qualified json)))

let load ?contract path =
  match read_file path with
  | Error _ as error -> error
  | Ok text -> (
      match parse_json path text with
      | Error _ as error -> error
      | Ok (`List _ as json) -> make ~source:path ~label:"contract" json
      | Ok (`Assoc _ as json) -> (
          match member "abi" json with
          | Some _ -> of_artifact path json
          | None -> of_solc_standard ~contract path json)
      | Ok _ ->
          Error
            (Bindgen_error.Shape
               {
                 path;
                 message =
                   "the input is not an ABI array, a Foundry or Hardhat \
                    artifact, or solc standard JSON";
               }))
