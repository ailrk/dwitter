(* Readable text from HTML pages and fragments. *)

val decode_entities : string -> string
val is_name_char    : char -> bool
val tag_end         : string -> int -> int
val find_ci         : string -> string -> int -> int option
val of_fragment     : string -> string
val of_html         : string -> string
val inline          : string -> string
