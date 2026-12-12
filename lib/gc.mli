(* The collector: deletes what [Liveness] says nothing will read again —
   one doc right after its task finishes ([collect]), or everything now and
   then ([sweep]).  Only files under the tmp dir and the sources' cache dirs
   are ever deleted. *)

open Types

type stats = {
  mutable tasks : int;   (* finished tasks collected after *)
  mutable files : int;   (* files and dirs deleted *)
  mutable bytes : int;
  mutable pages : int;   (* OCR page texts deleted *)
  mutable db_bytes : int;  (* returned to the disk from the database file *)
  mutable evicted : int;   (* removed docs deleted for good *)
  mutable purged  : int;   (* deleted workspaces purged *)
  mutable forgotten : int; (* audit entries past a year *)
}

(* How long a removed doc that nothing refers to is kept (then evicted). *)
val removed_doc_grace : float

type t

val create :
  store:Store.t -> data_dir:string -> tmp_dir:string -> cache_dirs:string list -> cache_roots:string list -> t

(* The watched sources' cache dirs changed (a source added or removed). *)
val set_cache_dirs : t -> string list -> unit

(* One doc; [also]: copies no longer recorded as source entries. *)
val collect : ?also:string list -> t -> doc_id:int -> doc_hash -> unit

(* Everything; orphaned cached files only once older than [grace] seconds. *)
val sweep : t -> grace:float -> stats

(* What [collect] freed since the last call; resets it. *)
val take_collected : t -> stats
