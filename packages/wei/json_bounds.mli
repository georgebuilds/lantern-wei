(** A bounded JSON nesting scan. *)

val exceeds_depth : max_depth:int -> string -> bool
(** [exceeds_depth ~max_depth text] is [true] when the braces and brackets
    outside JSON strings nest deeper than [max_depth]. It is a linear scan that
    lets a parser reject a hostile document before a JSON library recurses. *)
