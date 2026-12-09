(* The processing pipeline: docs (from [Watcher]) worked through
   as tasks (extract, render, OCR, compile, dweet, synthesize) by LLM and
   local runners, and the garbage they leave collected. *)

(* Record a log line: printed to stdout in columns, and passed to
   [log_fn] (the admin UI's log). *)
val log : log_fn:(Types.log_entry -> unit) -> string -> string -> string -> unit

(* Run the pipeline until cancelled: watch [sources], resume the stored
   queue, run tasks, handle admin commands from [ctl]. *)
val watch :
  env:Eio_unix.Stdenv.base ->
  sw:Eio.Switch.t ->
  cfg:Types.config ->
  store:Store.t ->
  on_dweet:(Types.dweet -> unit) ->
  on_synthesis:(Types.synthesis -> unit) ->
  sources:Source.t list ->
  log_fn:(Types.log_entry -> unit) ->
  Types.pipeline_control -> unit
