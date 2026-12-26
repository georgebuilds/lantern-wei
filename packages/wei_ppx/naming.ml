let keywords =
  [
    "and";
    "as";
    "asr";
    "assert";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "land";
    "lazy";
    "let";
    "lor";
    "lsl";
    "lsr";
    "lxor";
    "match";
    "method";
    "mod";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

let is_keyword name = List.mem name keywords
let is_upper = function 'A' .. 'Z' -> true | _ -> false
let is_lower = function 'a' .. 'z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false

let is_solidity_start = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' -> true
  | _ -> false

let is_solidity_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true
  | _ -> false

let is_solidity_identifier name =
  String.length name > 0
  && is_solidity_start name.[0]
  && String.for_all is_solidity_char name

let snake name =
  let length = String.length name in
  let buffer = Buffer.create (length + 8) in
  String.iteri
    (fun index character ->
      if is_upper character then begin
        let previous_is_word =
          index > 0 && (is_lower name.[index - 1] || is_digit name.[index - 1])
        in
        let previous_is_upper = index > 0 && is_upper name.[index - 1] in
        let next_is_lower = index + 1 < length && is_lower name.[index + 1] in
        let at_boundary =
          previous_is_word || (previous_is_upper && next_is_lower)
        in
        if
          at_boundary
          && Buffer.length buffer > 0
          && Buffer.nth buffer (Buffer.length buffer - 1) <> '_'
        then Buffer.add_char buffer '_';
        Buffer.add_char buffer (Char.lowercase_ascii character)
      end
      else if is_lower character || is_digit character || character = '_' then
        Buffer.add_char buffer character
      else Buffer.add_char buffer '_')
    name;
  Buffer.contents buffer

let lowercase_identifier ~fallback name =
  let name = snake name in
  if name = "" || name = "_" then fallback
  else
    let name = if is_digit name.[0] then "_" ^ name else name in
    if is_keyword name then name ^ "_" else name

let value_name name = lowercase_identifier ~fallback:"value" name
let field_name name = lowercase_identifier ~fallback:"arg" name

let module_name name =
  let raw = snake name in
  let name =
    if raw = "" || raw = "_" then "Event"
    else
      let candidate = value_name name in
      if is_lower candidate.[0] then
        String.make 1 (Char.uppercase_ascii candidate.[0])
        ^ String.sub candidate 1 (String.length candidate - 1)
      else "Event" ^ candidate
  in
  if name = "Wei" || name = "Stdlib" then name ^ "_event" else name

let constructor_name name =
  let name = snake name in
  if name = "" || name = "_" then "Error"
  else if is_lower name.[0] then
    String.make 1 (Char.uppercase_ascii name.[0])
    ^ String.sub name 1 (String.length name - 1)
  else if name.[0] = '_' then "Error" ^ name
  else "Error_" ^ name
