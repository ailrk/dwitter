(* The processing pipeline: docs (from [Watcher]) worked through
   as tasks (extract, render, OCR, compile, dweet, synthesize) by LLM and
   local runners, and the garbage they leave collected. *)

open Types

(* Record a log line: printed to stdout in columns, and passed to
   [log_fn] (the admin UI's log). *)
val log : log_fn:(log_entry -> unit) -> string -> string -> string -> unit

(* A point found in a chunk of a doc: merged into one of the chunk's points
   that says nearly the same (None), else saved as a new one (Some id). *)
val save_poi : Store.t -> doc_id:int -> chunk:int -> poi -> int option

(* A point with its chunk's text, its document's name and id. *)
val poi_chunk : Store.t -> int -> (poi * string * string * int) option

(* The most documents one trial in the lab may take. *)
val max_trial_docs : int

(* Run the pipeline until cancelled: watch [sources], resume the stored
   queue, run tasks, handle admin commands from [ctl]. *)
val watch :
  env:Eio_unix.Stdenv.base ->
  sw:Eio.Switch.t ->
  cfg:config ->
  store:Store.t ->
  on_dweet:(dweet -> unit) ->
  on_synthesis:(synthesis -> unit) ->
  sources:Source.t list ->
  log_fn:(log_entry -> unit) ->
  pipeline_control ->
  unit
