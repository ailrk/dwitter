(* Where documents come from: directories, S3 buckets, RSS/Atom feeds. *)

(* A document source.  [fingerprint] changes whenever the object may have
   changed (local: size + mtime; S3: ETag); the watcher only re-hashes on a
   fingerprint change.  [list_docs] raises if the listing can't be produced —
   an empty list always means "no documents". *)
type entry = {
  id          : string;   (* unique within its source *)
  name        : string;   (* what the doc is called: file name, article title *)
  fingerprint : string;
}

(* What an entry vanishing from the listing means.
   [Mirror]: the listing is the truth (a folder, a bucket) — the entry was
   deleted.  [Keep]: entries age out of the listing (a feed) — nothing was
   deleted, the doc stays. *)
type on_disappear = Mirror | Keep

type t = {
  name          : string;          (* unique among its workspace's sources *)
  spec          : string;          (* what it was made from (of_spec), options and all *)
  workspace     : Types.workspace_id;   (* the workspace its documents belong to *)
  poll_interval : float;           (* seconds between listings *)
  on_disappear  : on_disappear;
  cache_dir     : string option;   (* where it keeps local copies it fetched: files
                                      there are dwitter's to delete once no doc
                                      needs them (None: the files are the user's) *)
  settle        : bool;            (* wait until an entry is unchanged across two
                                      listings before fetching it: for files that
                                      may still be being written (a folder).  S3
                                      objects and feed items appear complete. *)
  list_docs     : unit -> entry list;
  fetch_doc     : entry -> string; (* -> local path; raises on failure *)
  upload        : Types.upload option;   (* None: it takes no uploads (a feed) *)
}

(* Whether an upload may be called [name]. *)
val check_upload_name : string -> (unit, string) result

type kind = {
  scheme : string;
  usage  : string;
  make   : env:Eio_unix.Stdenv.base -> data_dir:string -> string -> (t, string) result;
}

val cache_roots : data_dir:string -> string list
val usage       : unit -> string
val of_spec     : env:Eio_unix.Stdenv.base -> data_dir:string -> string -> (t, string) result

(* A workspace's inbox: a folder dwitter owns and always watches (Default's
   is DATA_DIR/docs).  [inbox] creates the folder. *)
val inbox_dir   : data_dir:string -> Types.workspace_id -> string
(* A workspace's own folder, DATA_DIR/workspaces/<id> (its inbox is in it);
   not Default's, whose inbox is DATA_DIR/docs. *)
val workspace_dir : data_dir:string -> Types.workspace_id -> string
val inbox       : data_dir:string -> Types.workspace_id -> t

(* A source's name as readers of the public feed see it, kind first, no
   server paths ("dir:/srv/papers" -> "dir papers",
   "rss:https://x.org/feed" -> "rss x.org/feed"). *)
val label       : string -> string
