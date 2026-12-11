(* The mermaid diagram of a post the model wrote. *)

(* Every ```mermaid ...``` block taken out of a post's text: (the text
   without them, the first one's code).  A post has one diagram. *)
val split_out : string -> string * string option

(* The diagram repaired so it renders — every node and edge label quoted,
   bare-text nodes named, labels spanning lines joined — or None when it
   isn't worth showing (no edges, labels saying nothing, the prompt's own
   example). *)
val clean : string -> string option
