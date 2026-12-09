(* A cheap nesting check that runs before Yojson allocates a document.

   Braces and brackets inside strings do not count. This catches hostile
   documents that would otherwise exhaust the stack inside the JSON parser. *)

let exceeds_depth ~max_depth text =
  let depth = ref 0 in
  let in_string = ref false in
  let escaped = ref false in
  let exceeded = ref false in
  String.iter
    (fun character ->
      if not !exceeded then
        if !in_string then (
          if !escaped then escaped := false
          else if character = '\\' then escaped := true
          else if character = '"' then in_string := false)
        else
          match character with
          | '"' -> in_string := true
          | '{' | '[' ->
              incr depth;
              if !depth > max_depth then exceeded := true
          | '}' | ']' -> decr depth
          | _ -> ())
    text;
  !exceeded
