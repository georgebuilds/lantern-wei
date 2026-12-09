type ('mutability, 'a) t = {
  target : Address.t;
  name : string;
  selector : string;
  encode : unit -> (string, Abi.error) result;
  decode : string -> ('a, Abi.error) result;
}

let make ~target ~name ~selector ~encode ~decode =
  { target; name; selector; encode; decode }

let target call = call.target
let name call = call.name
let selector call = call.selector
let encode call = call.encode ()
let decode call data = call.decode data
