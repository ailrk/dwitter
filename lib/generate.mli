(* Prompts and reply parsing for each LLM stage: POIs from text, a dweet
   from a POI, a synthesis from several POIs. *)

open Types

val detect_lang               : string -> string
val default_compile_prompt    : string
val chunk_text                : string -> string list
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
  corrections:string list ->
  lang:string ->
  string ->
  (poi list, string) result
val default_dweet_prompt      : string
val generate_dweet :
  env:Eio_unix.Stdenv.base ->
  cfg:config ->
  backend:llm_backend ->
  source_doc:string ->
  lang:string ->
  poi ->
  (dweet, string) result
val default_synthesize_prompt : string
val generate_synthesis :
  env:Eio_unix.Stdenv.base ->
  cfg:config ->
  backend:llm_backend ->
  lang:string ->
  (poi * string * string) list ->
  (synthesis, string) result
