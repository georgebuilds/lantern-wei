type t = { address : Address.t }

let at address = { address }
let address handle = handle.address
let equal left right = Address.equal left.address right.address

let pp formatter handle =
  Format.fprintf formatter "Contract(%a)" Address.pp handle.address
