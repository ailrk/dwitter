(* Publishes queued dweets to the feed at a steady rate. *)

type t = { interval_s : float; burst : int; }
val make : ?burst:int -> interval_s:float -> unit -> t
val post_one :
  store:Store.t -> on_post:(Types.dweet -> unit) -> t -> bool
val run :
  env:Eio_unix.Stdenv.base ->
  store:Store.t -> on_post:(Types.dweet -> unit) -> t -> 'a
