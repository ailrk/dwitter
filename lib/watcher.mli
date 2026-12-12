(* Sources -> docs: watches every configured source, keeps one registry of
   which entries hold which content, and keeps the docs table in step
   (new docs, renames, removals, revivals). *)

open Types

(* SHA-256 of a file's bytes: a doc's identity.  Runs in a systhread.
   Raises Sys_error if the file can't be read. *)
val hash_file : string -> doc_hash

(* What a doc change means for queued work, left to the pipeline. *)
type hooks = {
  log     : string -> string -> string -> unit;   (* name, tag, message *)
  queue   : doc -> int -> unit;                    (* a new doc: start its work *)
  requeue : int -> Task.t list -> unit;            (* a revived doc's tasks *)
  drop    : int -> doc_hash -> also:string list -> unit;
  (* a removed doc: drop its queued work and its files; [also]: local
     copies no longer listed in source_entries *)
}

type t

(* Starts from the entries stored at the last run, and forgets those of
   sources no longer configured.  [status] is kept up to date for the UI. *)
val create : store:Store.t -> sources:Source.t list -> status:source_status list ref -> hooks:hooks -> t

(* Scan every source at its interval until cancelled; no scans while
   [paused]. *)
val run : t -> clock:float Eio.Time.clock_ty Eio.Resource.t -> paused:bool ref -> unit

val sources : t -> Source.t list

(* Watch one more source from now on.  Error if one with its name is. *)
val add_source : t -> Source.t -> (unit, string) result

(* Stop watching the source called [name], as if it were no longer
   configured: a doc no other source holds is removed (its posts stay).
   Returns once no scan of it is running.  false: no such source. *)
val remove_source : t -> workspace:workspace_id -> string -> bool
