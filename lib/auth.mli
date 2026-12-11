(* Accounts: owners, admins and readers kept in the store, the built-in
   owner of --owner-password (stored nowhere), bots' API tokens, invite
   links and sessions.  The rules: who may manage whom (Types.Role), there
   stays an owner, passwords are hashed and guessing is slow.  Errors are
   messages for the person. *)

open Types

type t

(* [account]: the stored account; None for the built-in owner of
   --owner-password and for a bot's API token (an admin's rights) *)
type who = { account : int option; name : string; role : Role.t }

val create : store:Store.t -> password:string -> api_tokens:string list -> t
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
val create_invite  : t -> who -> role:Role.t -> (string, string) result   (* the link's token *)
val delete_invite  : t -> who -> id:int -> (unit, string) result
val accept_invite  :
  t -> token:string -> name:string -> password:string -> confirm:string -> (who, string) result
val start_session  : t -> who -> string
val end_session    : t -> string -> unit
