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

let generate_ocaml ~contract ~name ~out_dir path =
  match read_source ~contract path with
  | Error _ as error -> error
  | Ok source -> (
      let name =
        Option.value name
          ~default:
            (sanitize_module_name
               (default_module_name path
                  (Wei_ppx.Abi_source.contract_label source)))
      in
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
    "The generated module and file base name, for example $(b,erc20). It \
     defaults to the artifact contract name or the input file name."
  in
  Cmdliner.Arg.(
    value & opt (some string) None & info [ "name" ] ~docv:"NAME" ~doc)

let out_dir =
  let doc = "Write $(i,<name>.ml) and $(i,<name>.mli) to this directory." in
  Cmdliner.Arg.(value & opt string "." & info [ "out-dir" ] ~docv:"DIR" ~doc)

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

let command =
  Cmdliner.Cmd.group
    (Cmdliner.Cmd.info "wei-bindgen"
       ~doc:"Generate typed OCaml bindings from contract ABI JSON.")
    [ ocaml_command ]

let () = exit (Cmdliner.Cmd.eval' command)
