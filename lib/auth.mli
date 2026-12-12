(* Accounts — owners, account managers and users kept in the store, the
   built-in owner of --owner-password (stored nowhere), bots' API tokens —
   their access to workspaces, invite links and sessions.  The rules: who
   may manage which accounts (Types.Role), who may change a workspace's
   members, there stays an owner, passwords are hashed and guessing is
   slow.  Errors are messages for the person. *)

open Types

type t

(* Where an account's own access reaches. *)
type reach =
  | Everywhere                        (* an owner: manages every workspace *)
  | Memberships of int                (* a user: its account's memberships *)
  | Only of (workspace_id * Access.t) (* a bot: its token's workspace *)
  | Nowhere                           (* an account manager *)

(* [account]: the stored account; None for the built-in owner of
   --owner-password and for a bot's API token. *)
type who = { account : int option; name : string; role : Role.t; reach : reach }

(* [api_tokens]: each bot token with the workspace it is for, and its access there *)
val create :
  store:Store.t -> password:string -> api_tokens:(string * (workspace_id * Access.t)) list -> t
val has_users : t -> bool
val setup_code : t -> string   (* printed at startup while there is no owner *)
val has_builtin_owner : t -> bool   (* --owner-password was given *)

(* The account a request is from: its session token (from the cookie) or
   its bearer token. *)
val who : t -> session:string option -> bearer:string option -> who option
val login :
  clock:_ Eio.Time.clock -> t -> name:string -> password:string ->
  (who, [ `No_users | `Wrong ]) result
val setup :
  clock:_ Eio.Time.clock -> t -> code:string -> name:string -> password:string -> confirm:string ->
  (who, string) result
(* [actor] is who acts: accounts are managed downwards (Role.may_manage) *)
val add_user : t -> who -> name:string -> role:Role.t -> password:string -> (who, string) result
val change_password :
  clock:_ Eio.Time.clock -> t -> who -> session:string option ->
  current:string -> password:string -> confirm:string -> (unit, string) result
val reset_password : t -> who -> id:int -> password:string -> (unit, string) result
val set_role       : t -> who -> id:int -> role:Role.t -> (unit, string) result
val delete_user    : t -> who -> id:int -> (unit, string) result
(* What a request from [who] (None: not signed in) may do in a workspace:
   its own access, else reading if the visibility allows. *)
val access         : t -> who option -> workspace_id -> Access.t option
val workspaces_of  : t -> who option -> (workspace_id * Access.t) list   (* those it may see, not deleted *)
val may_use_admin  : t -> who -> bool   (* manages accounts, or edits or manages a workspace *)
(* Members and visibility: changed by the owner or the workspace's
   (signed-in) managers only. *)
val may_grant      : t -> who -> workspace_id -> bool
val set_visibility : t -> who -> workspace_id -> Visibility.t -> (unit, string) result
val set_member     : t -> who -> workspace:workspace_id -> user:int -> Access.t -> (unit, string) result
val remove_member  : t -> who -> workspace:workspace_id -> user:int -> (unit, string) result
(* Workspaces: created by the owner or anyone running one ([created_by]
   makes the creator its manager); deleted and restored as [may_grant];
   held by the owner only. *)
val may_create_workspace : t -> who -> bool
val created_by           : t -> who -> workspace_id -> unit
val may_hold             : who -> bool
(* [membership]: the account joins that workspace too *)
val create_invite  :
  t -> who -> role:Role.t -> ?membership:workspace_id * Access.t -> unit -> (string, string) result
val delete_invite  : t -> who -> id:int -> (unit, string) result
val accept_invite  :
  t -> token:string -> name:string -> password:string -> confirm:string -> (who, string) result
val start_session  : t -> who -> string
val end_session    : t -> string -> unit
