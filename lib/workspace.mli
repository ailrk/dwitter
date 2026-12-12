(* A workspace's lifecycle: live, deleted (restorable for [undo_window]),
   then purged.  Default is never deleted; a legal hold blocks deleting and
   purging.  Errors are messages for the person. *)

open Types

val undo_window    : float
val create         : Store.t -> name:string -> (workspace_id, string) result
val delete         : Store.t -> workspace_id -> (unit, string) result
val restore        : Store.t -> workspace_id -> (unit, string) result
val set_legal_hold : Store.t -> workspace_id -> bool -> (unit, string) result

(* Deleted workspaces past the undo window and not held. *)
val due_for_purge  : Store.t -> workspace_id list
