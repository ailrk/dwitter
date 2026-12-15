(* The queue of tasks waiting for a runner, and the order they are served
   in: a trial's (the lab's) first, whatever its workspace; then workspaces
   not paused take turns by weight (weighted fair queuing,
   counted in tasks; one back from idle starts level, with no banked turns),
   then the workspace's strategy chooses among its docs, bumped
   ones (Boost.Up) first and dropped ones last — within the workspace, so a
   bump never jumps another workspace's turn. *)

open Types

type t

(* What the queue asks of a workspace as it chooses: its share of turns
   (>= 1), whether its tasks wait, and which of its docs goes next. *)
type settings = { weight : int; paused : bool; strategy : strategy }

(* [workspace_of]: a doc's workspace (asked once per doc). *)
val create : workspace_of:(int -> workspace_id) -> settings_of:(workspace_id -> settings) -> t

val push      : t -> int -> Task.t -> unit        (* [push q doc_id task] *)
val push_many : t -> int -> Task.t list -> unit
val bulk_load : t -> (int * Task.t) list -> unit  (* at startup: (doc_id, task), in order *)

(* Block until a task [accept] takes is queued, and take it. *)
val pop : ?accept:(Task.t -> bool) -> t -> Task.t

(* Up: served first within its workspace (the latest bumped first); Down:
   last. *)
val set_boost  : t -> int -> Boost.t -> unit
val remove_doc : t -> int -> unit                 (* its tasks dropped: it was removed *)

(* Set a doc aside, with its queued tasks and [tasks], until [unpark]: for a
   doc none of whose tasks can run yet.  True when it wasn't parked yet. *)
val park   : t -> int -> Task.t list -> bool
val unpark : t -> int -> unit

(* A workspace's settings changed (it resumed): waiting runners look again. *)
val wake : t -> unit
