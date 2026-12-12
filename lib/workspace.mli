(* A workspace's rules, whoever acts (that is Policy's): its lifecycle —
   live, deleted (restorable for [undo_window]), then purged; Default is
   never deleted; a legal hold blocks deleting and purging — and, while
   live, its members and visibility.  Errors are messages for the person. *)

open Types

val undo_window    : float
val create         : Store.t -> name:string -> (workspace_id, string) result
val delete         : Store.t -> workspace_id -> (unit, string) result
val restore        : Store.t -> workspace_id -> (unit, string) result
val live           : Store.t -> workspace_id -> (Store.workspace, string) result   (* exists, not deleted *)
val set_visibility : Store.t -> workspace_id -> Visibility.t -> (unit, string) result
val set_member     : Store.t -> workspace_id -> user:int -> Access.t -> (unit, string) result   (* users only *)
val remove_member  : Store.t -> workspace_id -> user:int -> (unit, string) result
val set_paused     : Store.t -> workspace_id -> bool -> (unit, string) result       (* its tasks wait *)
val set_strategy   : Store.t -> workspace_id -> strategy -> (unit, string) result   (* which of its docs next *)
val set_delivery   : Store.t -> workspace_id -> delivery -> (unit, string) result   (* how its posts reach its feed *)
val set_weight     : Store.t -> workspace_id -> int -> (unit, string) result   (* 1-100: its share of turns *)
val set_legal_hold : Store.t -> workspace_id -> bool -> (unit, string) result

(* Deleted workspaces past the undo window and not held. *)
val due_for_purge  : Store.t -> workspace_id list
