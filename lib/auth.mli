(* Who a request is from, and the accounts: the owner and users kept in the
   store, the built-in owner of --owner-password (stored
   nowhere), bots' API tokens (each for one workspace), invite links and
   sessions.  The rules kept here: there stays an owner, passwords are
   hashed and guessing is slow; who may change what is Policy's.  Errors
   are messages for the person. *)

open Types

type t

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
(* [actor] is who acts; Policy says whether it may *)
val add_user : t -> who -> name:string -> password:string -> (who, string) result   (* a user, with no permission yet *)
val change_password :
  clock:_ Eio.Time.clock -> t -> who -> session:string option ->
  current:string -> password:string -> confirm:string -> (unit, string) result
val reset_password : t -> who -> id:int -> password:string -> (unit, string) result
(* Another user's permissions: never the owner's, nor one's own. *)
val set_permissions : t -> who -> id:int -> Permission.t list -> (unit, string) result
val delete_user    : t -> who -> id:int -> (unit, string) result
(* [membership]: the account joins that workspace too *)
val create_invite  :
  t -> who -> ?membership:workspace_id * Access.t -> unit -> (string, string) result
val delete_invite  : t -> who -> id:int -> (unit, string) result
val accept_invite  :
  t -> token:string -> name:string -> password:string -> confirm:string -> (who, string) result
val start_session  : t -> who -> string
val end_session    : t -> string -> unit
