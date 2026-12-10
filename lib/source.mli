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
  name          : string;          (* unique among the configured sources *)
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
  upload        : (name:string -> ((string -> unit) -> unit) -> (unit, upload_error) result) option;
                                   (* add a file from the admin UI: [upload ~name
                                      body], where [body f] feeds its bytes to [f].
                                      Never replaces an existing file; raises on
                                      I/O errors.  None: the source takes no
                                      uploads (a feed). *)
}

and upload_error =
  | Exists             (* a file with that name is already there *)
  | Invalid of string  (* the name or kind of file isn't accepted *)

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
