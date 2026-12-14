(* Who may do what: every rule about rights, in one place, and nothing
   else — the checks here don't look at whether the things acted on exist
   (Workspace, Auth do), and change nothing.

   A caller's access to a workspace is its own (its reach: an owner's
   everywhere, a user's memberships, a bot's token) or, failing that, what
   the workspace's visibility gives: reading, to anyone if public, to any
   signed-in user if internal.  Errors are messages for the person. *)

open Types

(* What a request from [who] (None: not signed in) may do in a workspace. *)
val access        : Store.t -> who option -> workspace_id -> Access.t option
val workspaces_of : Store.t -> who option -> (workspace_id * Access.t) list   (* not deleted *)

(* The workspace a request from [who] is about when it names none: a bot's
   token's; anyone else's, Default (what clients that don't know
   workspaces always saw). *)
val home : who option -> workspace_id

(* The admin panel: whoever manages accounts, or edits or runs a workspace. *)
val may_use_panel : Store.t -> who -> bool

type action =
  | Manage_accounts of Role.t     (* add, change, reset, delete accounts of this role *)
  | Invite of Role.t * (workspace_id * Access.t) option   (* an account, and a membership *)
  | Create_workspace              (* the owner, or anyone running one *)
  | Run_workspace of workspace_id (* members, visibility, deleting, restoring, its audit log *)
  | Hold_workspace                (* a legal hold: the owner *)
  | Run_instance                  (* stats, logs, pausing, strategy, workspaces' weights, the whole audit log: the owner *)
  | Open_document of workspace_id (* a source document itself: its members and the owner, never visitors of a public feed *)

val check  : Store.t -> who -> action -> (unit, string) result
val allows : Store.t -> who -> action -> bool

(* Who runs a workspace [who] creates: its account, when that is a user's
   (an owner runs every workspace anyway). *)
val creator_member : who -> int option
