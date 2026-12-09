(* Publishes queued dweets to the feed at a steady rate, each from the doc
   posted from least recently. *)

(* Publish the next queued dweet now (logged under [tag]); false when none
   is queued. *)
val post_next :
  store:Store.t ->
  on_post:(Types.dweet -> unit) ->
  log:(string -> string -> string -> unit) ->
  tag:string ->
  bool

(* Publish up to [burst] dweets every [interval] seconds, until cancelled. *)
val run :
  clock:_ Eio.Time.clock ->
  store:Store.t ->
  on_post:(Types.dweet -> unit) ->
  log:(string -> string -> string -> unit) ->
  interval:float ->
  burst:int ->
  'a
