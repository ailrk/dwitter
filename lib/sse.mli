(* Server-sent events fan-out: subscribers each with a bounded queue;
   [broadcast] never blocks, and drops (and closes) a subscriber that
   stopped reading. *)

open Types

type event = {
  cursor : Store.Cursor.t option;   (* feed items: the SSE event id *)
  data   : string;
}

type subscriber
type t

val create : unit -> t

(* [close]: shuts the connection down (unblocking a write to a dead client);
   [workspace]: it hears that workspace's items only. *)
val subscriber  : close:(unit -> unit) -> workspace:workspace_id -> subscriber
val subscribe   : t -> subscriber -> unit
val unsubscribe : t -> subscriber -> unit
val next        : subscriber -> event   (* blocks *)

(* [workspace]: heard by that workspace's subscribers only; None: by all *)
val broadcast : ?cursor:Store.Cursor.t -> ?workspace:workspace_id -> t -> string -> unit
