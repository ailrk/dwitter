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

type ctx = {
  store        : Store.t;
  broker       : broker;
  filter_cache : (float * workspace_id * Store.filter_hits) option ref;
  status_cache : status_cache;
  ctl          : pipeline_control;
  get_logs     : unit -> log_entry list;
  post_now     : workspace_id -> bool;   (* its next queued post, now *)
  serve_mode   : bool;
  web_dir      : string option;   (* None: the copy built into the binary *)
  data_dir     : string;          (* where uploads go *)
  auth         : Auth.t;
}

(* Answer one request (what [start] serves with). *)
val make_handler :
  env:Eio_unix.Stdenv.base -> ctx ->
  [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t -> Http_server.request -> unit

(* Serve the UI and API on [cfg.port] until cancelled. *)
val start : env:Eio_unix.Stdenv.base -> sw:Eio.Switch.t -> cfg:config -> ctx -> 'a
