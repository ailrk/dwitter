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

(* Admin login sessions. *)
module Sessions : sig
  type t
  val create : unit -> t
end

type ctx = {
  store          : Store.t;
  broker         : broker;
  filter_cache   : (float * string list * string list) option ref;
  status_cache   : status_cache;
  ctl            : pipeline_control;
  get_logs       : unit -> log_entry list;
  post_now       : unit -> bool;
  serve_mode     : bool;
  web_dir        : string option;   (* None: the copy built into the binary *)
  admin_password : string;
  api_tokens     : string list;   (* bearer tokens for bots; admin rights *)
  sessions       : Sessions.t;
}

(* Serve the UI and API on [cfg.port] until cancelled. *)
val start : env:Eio_unix.Stdenv.base -> sw:Eio.Switch.t -> cfg:config -> ctx -> 'a
