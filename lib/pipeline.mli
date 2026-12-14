(* The processing pipeline: docs (from [Watcher]) worked through
   as tasks (extract, render, OCR, compile, dweet, synthesize) by LLM and
   local runners, and the garbage they leave collected. *)

open Types

(* Record a log line: printed to stdout in columns, and passed to
   [log_fn] (the admin UI's log). *)
val log : log_fn:(log_entry -> unit) -> string -> string -> string -> unit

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
