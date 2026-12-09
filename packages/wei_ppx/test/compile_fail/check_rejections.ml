(* Typecheck a rejected program against the real generated bindings.

   The checker shells out to the compiler that is running the test, so the
   diagnostics come from the same OCaml version as the CI matrix. It exits 1
   for a rejected program, 0 for an accepted one, and 2 for a harness failure. *)

let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let write_file path contents =
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel contents)

let find_build_dir () =
  match Sys.getenv_opt "INSIDE_DUNE" with
  | Some dir
    when Sys.file_exists (Filename.concat dir "packages/wei/.wei.objs/byte") ->
      Some dir
  | _ ->
      let rec search dir =
        let candidate = Filename.concat dir "packages/wei/.wei.objs/byte" in
        if Sys.file_exists candidate then Some dir
        else
          let parent = Filename.dirname dir in
          if String.equal parent dir then None else search parent
      in
      search (Sys.getcwd ())

let generate_module abi_path =
  match Wei_ppx.Abi_source.load abi_path with
  | Error error -> failwith (Wei_ppx.Bindgen_error.message error)
  | Ok source -> (
      match
        Wei_ppx.Generator.generate
          (Wei_ppx.Generator.default_options "erc20")
          source
      with
      | Error error -> failwith (Wei_ppx.Bindgen_error.message error)
      | Ok (ml, mli) -> (ml, mli))

let contains text fragment =
  let fragment_length = String.length fragment in
  if fragment_length = 0 then true
  else
    let rec loop index =
      index + fragment_length <= String.length text
      && (String.sub text index fragment_length = fragment || loop (index + 1))
    in
    loop 0

let typecheck ~root source =
  let source_path = Filename.temp_file "wei-rejection" ".ml" in
  let output_path = Filename.chop_extension source_path ^ ".cmo" in
  let log_path = source_path ^ ".log" in
  write_file source_path source;
  let wei_dir = Filename.concat root "packages/wei/.wei.objs/byte" in
  let wei_eio_dir =
    Filename.concat root "packages/wei_eio/.wei_eio.objs/byte"
  in
  let packages =
    "zarith,digestif,secp256k1,yojson,eio,cohttp-eio,http,tls,tls-eio,ca-certs,domain-name,mirage-crypto-rng,uri"
  in
  let command =
    Printf.sprintf
      "ocamlfind ocamlc -w -a -c -o %s -I %s -I %s -package %s %s > %s 2>&1"
      (Filename.quote output_path)
      (Filename.quote wei_dir)
      (Filename.quote wei_eio_dir)
      (Filename.quote packages)
      (Filename.quote source_path)
      (Filename.quote log_path)
  in
  let status = Sys.command command in
  let log = if Sys.file_exists log_path then read_file log_path else "" in
  List.iter
    (fun path -> try Sys.remove path with Sys_error _ -> ())
    [
      source_path;
      output_path;
      log_path;
      Filename.chop_extension source_path ^ ".cmi";
    ];
  (status, log)

let parse_arguments () =
  match Array.to_list Sys.argv |> List.tl with
  | [ "--expect"; expect; "--abi"; abi; snippet ] -> (expect, abi, snippet)
  | _ -> failwith "usage: check_rejections --expect TEXT --abi ABI SNIPPET"

let () =
  try
    let expect, abi_path, snippet_path = parse_arguments () in
    let root =
      match find_build_dir () with
      | Some root -> root
      | None -> failwith "cannot find the wei build directory"
    in
    let generated_ml, generated_mli = generate_module abi_path in
    let snippet = read_file snippet_path in
    let source =
      "module Erc20 : sig\n" ^ generated_mli ^ "\nend = struct\n" ^ generated_ml
      ^ "\nend\n\n" ^ snippet
    in
    let status, log = typecheck ~root source in
    if status = 0 then begin
      print_endline "accepted";
      exit 0
    end
    else if contains log expect then begin
      print_endline "rejected";
      exit 1
    end
    else begin
      Printf.eprintf "rejected with an unexpected diagnostic:\n%s\n%!" log;
      exit 2
    end
  with Failure message ->
    Printf.eprintf "check_rejections: %s\n%!" message;
    exit 2
