(* Prompts and reply parsing for each LLM stage: POIs from text, a dweet
   from a POI, a synthesis from several POIs.  Each prompt is a template's
   [instructions] (Template) followed by the fixed part below: the rules
   and reply format the parsing here relies on. *)

open Types

val detect_lang               : string -> string
(* The fixed end of a compile prompt: the rules, and the reply's format
   made from the mode's fields. *)
val compile_rules             : Field.spec list -> string
val post_format               : string
val synthesis_format          : string
val chunk_text                : string -> string list
val chunk_spans               : string -> (int * int) list   (* each chunk's (start, end) in the text *)
val chunk_of                  : string -> int * int -> string   (* copies one span only *)
val chunk_count               : int -> int   (* chunks of a text of n bytes *)
val settled_spans             : string -> (int * int) list
val settled_chunks            : string -> string list
val similar                   : string -> string -> bool
val merge_pois                : poi -> poi -> poi

(* A post the model looped on: over a third of its lines and sentences
   repeat (any language; diagram code too). *)
val is_repetitive             : string -> bool
val compile_chunk :
  env:Eio_unix.Stdenv.base ->
  cfg:config ->
  backend:llm_backend ->
  instructions:string ->
  fields:Field.spec list ->
  reject:string list ->
  corrections:string list ->
  lang:string ->
  string ->
  (poi list, string) result
val generate_dweet :
  env:Eio_unix.Stdenv.base ->
  cfg:config ->
  backend:llm_backend ->
  instructions:string ->
  fields:Field.spec list ->
  source_doc:string ->
  lang:string ->
  poi ->
  (dweet, string) result
val generate_synthesis :
  env:Eio_unix.Stdenv.base ->
  cfg:config ->
  backend:llm_backend ->
  instructions:string ->
  fields:Field.spec list ->
  lang:string ->
  (poi * string * string) list ->
  (synthesis, string) result
