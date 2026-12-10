(* Which of a doc's intermediate resources may still be read: traced from the
   tasks that can still run.  The rules are in liveness.ml's header. *)

open Types

type resource =
  | Source_copy   (* the local copy a source downloaded (S3 object, feed item) *)
  | Work_dir      (* tmp/<hash>: rendered page images, pdftotext output *)
  | Page_texts    (* the doc's OCR page texts *)

type keep =
  | Cache         (* re-created on demand: kept while strongly reachable *)
  | Record        (* costly to redo: kept while reachable at all *)

type strength = Weak | Strong

val keep_of       : resource -> keep
val reads         : has_text:bool -> Task.kind -> resource list
val root_strength : Task.Status.t -> strength option

(* What of a doc must be kept. *)
type live = {
  source_copy : bool;
  work_dir    : bool;
  page_texts  : bool;
}

val nothing  : live

(* The rule itself, on a doc's roots: (kind, status) of its tasks not done. *)
val of_roots : has_text:bool -> (Task.kind * Task.Status.t) list -> live

(* One doc, from the store. *)
val trace     : Store.t -> doc_hash -> live

(* Every doc with a root, in one pass; [lookup] gives [nothing] for the rest. *)
val trace_all : Store.t -> (doc_hash, live) Hashtbl.t
val lookup    : (doc_hash, live) Hashtbl.t -> doc_hash -> live
