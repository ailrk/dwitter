(* Publishes queued dweets to each workspace's feed, as its delivery says
   (Types.delivery): one at a time at a steady rate, each from the doc
   posted from least recently; or a document's all together once it is
   done. *)

(* Publish a workspace's next queued dweet now (logged under [tag]); false
   when none is queued. *)
val post_next :
  store:Store.t ->
  on_post:(Types.dweet -> unit) ->
  log:(string -> string -> string -> unit) ->
  tag:string ->
  workspace:Types.workspace_id ->
  bool

(* Until cancelled: every few seconds, the posts of At_once workspaces'
   finished documents; for each Drip workspace, one post every [interval]
   seconds. *)
val run :
  clock:_ Eio.Time.clock ->
  store:Store.t ->
  on_post:(Types.dweet -> unit) ->
  log:(string -> string -> string -> unit) ->
  interval:float ->
  'a
