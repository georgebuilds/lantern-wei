(* Internal helpers shared by the wei library. This module is private and is
   not part of the installed API. *)

let ok = function
  | Ok value -> value
  | Error _ -> invalid_arg "wei: internal invariant violated"
