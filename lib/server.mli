(* The web UI and JSON API: feed, items, SSE stream, admin endpoints. *)

open Types

(* Results of the expensive status queries, refreshed in the background. *)
type status_cache

val make_status_cache : unit -> status_cache

(* Fan-out of server-sent events to connected clients. *)
type broker

val make_broker : unit -> broker

(* Announce a newly published dweet or synthesis ([item_type] "dweet" or
   "synthesis") to stream subscribers. *)
val broadcast_item : broker -> Store.t -> item_type:string -> int -> unit

(* Accounts: users (admins and readers) kept in [store], the admin of
   --owner-password ([password], stored nowhere), bots' API tokens, invite
   links and sessions.  Errors are messages for the person. *)
module Auth : sig
  type t

  (* [account]: the stored account; None for the built-in owner of
     --owner-password and for a bot's API token (an admin's rights) *)
  type who = { account : int option; name : string; role : Role.t }

  val create : store:Store.t -> password:string -> api_tokens:string list -> t
  val has_users : t -> bool
  val setup_code : t -> string   (* printed at startup while there is no admin *)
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
end

type ctx = {
  store        : Store.t;
  broker       : broker;
  filter_cache : (float * Store.filter_hits) option ref;
  status_cache : status_cache;
  ctl          : pipeline_control;
  get_logs     : unit -> log_entry list;
  post_now     : unit -> bool;
  serve_mode   : bool;
  web_dir      : string option;   (* None: the copy built into the binary *)
  private_mode : bool;            (* the feed only for those signed in *)
  auth         : Auth.t;
}

(* Serve the UI and API on [cfg.port] until cancelled. *)
val start : env:Eio_unix.Stdenv.base -> sw:Eio.Switch.t -> cfg:config -> ctx -> 'a
