open Ppxlib

let generated_module_name path =
  let name = Filename.remove_extension (Filename.basename path) in
  let name =
    String.map
      (fun character ->
        match character with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> character
        | _ -> '_')
      name
  in
  if name = "" then "contract"
  else
    match name.[0] with
    | 'a' .. 'z' | 'A' .. 'Z' -> name
    | _ -> "contract_" ^ name

let resolve_path ~input_name path =
  let candidates =
    if Filename.is_relative path then
      [ Filename.concat (Filename.dirname input_name) path; path ]
    else [ path ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some path -> path
  | None -> Filename.concat (Filename.dirname input_name) path

let expand ~ctxt path =
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  let input_name = Expansion_context.Extension.input_name ctxt in
  let path = resolve_path ~input_name path in
  match Wei_ppx.Abi_source.load path with
  | Error error ->
      Location.raise_errorf ~loc "%s" (Wei_ppx.Bindgen_error.message error)
  | Ok source -> (
      match
        Wei_ppx.Generator.generate
          (Wei_ppx.Generator.default_options (generated_module_name path))
          source
      with
      | Error error ->
          Location.raise_errorf ~loc "%s" (Wei_ppx.Bindgen_error.message error)
      | Ok (ml, _) -> (
          try
            let lexbuf = Lexing.from_string ml in
            Location.init lexbuf path;
            let structure = Parse.implementation lexbuf in
            Ast_builder.Default.pmod_structure ~loc structure
          with exn ->
            Location.raise_errorf ~loc "generated code is invalid: %s"
              (Printexc.to_string exn)))

let extension =
  Extension.V3.declare "wei.contract" Extension.Context.module_expr
    Ast_pattern.(single_expr_payload (estring __))
    (fun ~ctxt path -> expand ~ctxt path)

let () = Driver.register_transformation "wei" ~extensions:[ extension ]
