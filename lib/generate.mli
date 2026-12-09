(* Prompts and reply parsing for each LLM stage: POIs from text, a dweet
   from a POI, a synthesis from several POIs. *)

val detect_lang : string -> string
val default_compile_prompt : string
val chunk_text : string -> string list
val similar : string -> string -> bool
val merge_pois : Types.poi -> Types.poi -> Types.poi
val compile_chunk :
  env:Eio_unix.Stdenv.base ->
  cfg:Types.config ->
  backend:Types.llm_backend ->
  corrections:string list ->
  lang:string -> string -> (Types.poi list, string) result
val default_dweet_prompt : string
val generate_dweet :
  env:Eio_unix.Stdenv.base ->
  cfg:Types.config ->
  backend:Types.llm_backend ->
  source_doc:string ->
  lang:string -> Types.poi -> (Types.dweet, string) result
val floats_to_json : float list -> string
val default_synthesize_prompt : string
val generate_synthesis :
  env:Eio_unix.Stdenv.base ->
  cfg:Types.config ->
  backend:Types.llm_backend ->
  lang:string ->
  (Types.poi * string * string) list ->
  (Types.synthesis, string) result
