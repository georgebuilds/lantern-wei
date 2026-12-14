open Wei

let default_module_name path label =
  match label with
  | Some label when label <> "contract" && label <> "" -> (
      match String.rindex_opt label ':' with
      | Some index ->
          String.sub label (index + 1) (String.length label - index - 1)
      | None -> label)
  | _ -> Filename.remove_extension (Filename.basename path)

let sanitize_module_name name =
  String.map
    (fun character ->
      match character with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> character
      | _ -> '_')
    name

let read_source ~contract path =
  match Wei_ppx.Abi_source.load ?contract path with
  | Ok source -> Ok source
  | Error error -> Error (Wei_ppx.Bindgen_error.message error)

let write_file path contents =
  try
    Out_channel.with_open_bin path (fun channel ->
        Out_channel.output_string channel contents);
    Ok ()
  with Sys_error message -> Error (Printf.sprintf "%s: %s" path message)

let module_name path name source =
  Option.value name
    ~default:
      (sanitize_module_name
         (default_module_name path (Wei_ppx.Abi_source.contract_label source)))

let generate_ocaml ~contract ~name ~out_dir path =
  match read_source ~contract path with
  | Error _ as error -> error
  | Ok source -> (
      let name = module_name path name source in
      match
        Wei_ppx.Generator.generate
          (Wei_ppx.Generator.default_options name)
          source
      with
      | Error error -> Error (Wei_ppx.Bindgen_error.message error)
      | Ok (ml, mli) -> (
          if not (Sys.file_exists out_dir) then
            Error
              (Printf.sprintf "%s: the output directory does not exist" out_dir)
          else
            let ml_path = Filename.concat out_dir (name ^ ".ml") in
            let mli_path = Filename.concat out_dir (name ^ ".mli") in
            match write_file mli_path mli with
            | Error _ as error -> error
            | Ok () -> write_file ml_path ml))

let is_decimal text =
  String.length text > 0
  && String.for_all (function '0' .. '9' -> true | _ -> false) text

let parse_address text =
  match String.index_opt text ':' with
  | None -> Error (Printf.sprintf "%S is not <chain-id>:<address>" text)
  | Some index -> (
      let chain_text = String.sub text 0 index in
      let address =
        String.sub text (index + 1) (String.length text - index - 1)
      in
      if not (is_decimal chain_text) then
        Error
          (Printf.sprintf "%S is not a positive decimal chain id" chain_text)
      else
        match
          try Some (Z.of_string chain_text) with Invalid_argument _ -> None
        with
        | None -> Error (Printf.sprintf "%S is not a chain id" chain_text)
        | Some chain_id when Z.sign chain_id <= 0 ->
            Error
              (Printf.sprintf "%S is not a positive decimal chain id" chain_text)
        | Some chain_id -> (
            match Address.of_string address with
            | Ok address -> Ok (chain_id, address)
            | Error error ->
                Error
                  (Format.asprintf "invalid address %S: %a" address
                     Address.pp_error error)))

let generate_typescript ~contract ~name ~out ~check ~addresses path =
  match read_source ~contract path with
  | Error _ as error -> error
  | Ok source -> (
      let name = module_name path name source in
      match
        List.fold_left
          (fun acc text ->
            match (acc, parse_address text) with
            | Error _, _ -> acc
            | Ok entries, Ok entry -> Ok (entry :: entries)
            | Ok _, Error message -> Error message)
          (Ok []) addresses
      with
      | Error _ as error -> error
      | Ok addresses -> (
          match
            Wei_ppx.Typescript.generate
              { Wei_ppx.Typescript.name; addresses = List.rev addresses }
              source
          with
          | Error error -> Error (Wei_ppx.Bindgen_error.message error)
          | Ok contents -> (
              let output_path = Option.value out ~default:(name ^ ".ts") in
              if check then
                let current =
                  if Sys.file_exists output_path then
                    try
                      let channel = open_in_bin output_path in
                      Fun.protect
                        ~finally:(fun () -> close_in channel)
                        (fun () ->
                          Ok
                            (really_input_string channel
                               (in_channel_length channel)))
                    with Sys_error message ->
                      Error (Printf.sprintf "%s: %s" output_path message)
                  else Ok ""
                in
                match current with
                | Error _ as error -> error
                | Ok current ->
                    if String.equal current contents then Ok `Current
                    else
                      Ok
                        (`Stale
                           (Printf.sprintf
                              "%s is stale; run wei-bindgen typescript %s \
                               --name %s --out %s"
                              output_path path name output_path))
              else
                match write_file output_path contents with
                | Ok () -> Ok `Written
                | Error _ as error -> error)))

let input =
  let doc = "The ABI JSON array, artifact, or solc standard JSON file." in
  Cmdliner.Arg.(required & pos 0 (some file) None & info [] ~docv:"INPUT" ~doc)

let contract =
  let doc =
    "Select one contract from solc standard JSON. Use $(b,<file>:<name>) when \
     the name is ambiguous."
  in
  Cmdliner.Arg.(
    value & opt (some string) None & info [ "contract" ] ~docv:"CONTRACT" ~doc)

let module_name =
  let doc =
    "The generated module or constant prefix, for example $(b,erc20). It \
     defaults to the artifact contract name or the input file name."
  in
  Cmdliner.Arg.(
    value & opt (some string) None & info [ "name" ] ~docv:"NAME" ~doc)

let out_dir =
  let doc = "Write $(i,<name>.ml) and $(i,<name>.mli) to this directory." in
  Cmdliner.Arg.(value & opt string "." & info [ "out-dir" ] ~docv:"DIR" ~doc)

let out =
  let doc = "Write the TypeScript module to this file." in
  Cmdliner.Arg.(
    value & opt (some string) None & info [ "out" ] ~docv:"FILE" ~doc)

let check =
  let doc =
    "Do not write; exit 1 when the output file would change. Use this in CI."
  in
  Cmdliner.Arg.(value & flag & info [ "check" ] ~doc)

let addresses =
  let doc =
    "Add a $(b,<chain-id>:<address>) entry to the exported address map. Repeat \
     for several chains."
  in
  Cmdliner.Arg.(
    value & opt_all string [] & info [ "address" ] ~docv:"CHAIN:ADDRESS" ~doc)

let report = function
  | Ok `Written | Ok `Current -> Cmdliner.Cmd.Exit.ok
  | Ok (`Stale message) ->
      Printf.eprintf "wei-bindgen: %s\n%!" message;
      1
  | Error message ->
      Printf.eprintf "wei-bindgen: %s\n%!" message;
      1

let ocaml_command =
  let doc = "Generate typed OCaml contract bindings." in
  let run path contract module_name out_dir =
    match generate_ocaml ~contract ~name:module_name ~out_dir path with
    | Ok () -> Cmdliner.Cmd.Exit.ok
    | Error message ->
        Printf.eprintf "wei-bindgen: %s\n%!" message;
        2
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "ocaml" ~doc)
    Cmdliner.Term.(const run $ input $ contract $ module_name $ out_dir)

let typescript_command =
  let doc = "Emit the ABI as a TypeScript const for viem." in
  let run path contract name out check addresses =
    report (generate_typescript ~contract ~name ~out ~check ~addresses path)
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "typescript" ~doc)
    Cmdliner.Term.(
      const run $ input $ contract $ module_name $ out $ check $ addresses)

let command =
  Cmdliner.Cmd.group
    (Cmdliner.Cmd.info "wei-bindgen"
       ~doc:
         "Generate OCaml bindings and TypeScript ABIs from contract ABI JSON.")
    [ ocaml_command; typescript_command ]

let () = exit (Cmdliner.Cmd.eval' command)
