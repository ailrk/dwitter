(* Which of a doc's intermediate resources may still be read — the one rule
   garbage collection follows.

   Like a tracing GC whose stack is the task table: every task that can still
   run is a root, and a resource is live while some root reads it.

   Roots, by the task's status:
     pending, running, failed (waiting for a retry) -> Strong: it will run
     cancelled (its doc was removed)                -> Weak:   it runs only if
                                                               the doc comes back
     done                                           -> not a root

   Edges: what each task kind reads ([reads], below).  A task that reads "the
   doc's text so far" reads its OCR page texts only until the full text is
   stored; after that they are superseded and no task reaches them.

   Resources, by how they are kept:
     Cache  — re-created on demand (a copy re-downloaded by the watcher, a
              page re-rendered): kept while strongly reachable.
     Record — costly or impossible to redo (an OCR page text cost a model
              call): kept while reachable at all, strongly or weakly.

   So a removed doc keeps its page texts (its cancelled OCR tasks may still
   run) but not its downloaded copy or page images (those are fetched and
   rendered again if it comes back).  The doc's stored text, POIs and posts
   are permanent and not managed here. *)

open Types

type resource =
  | Source_copy   (* the local copy a source downloaded (S3 object, feed item) *)
  | Work_dir      (* tmp/<hash>: rendered page images, pdftotext output *)
  | Page_texts    (* the doc's OCR page texts (doc_pages) *)

type keep = Cache | Record

let keep_of = function
  | Source_copy | Work_dir -> Cache
  | Page_texts             -> Record

(* What a task of [kind] reads.  [has_text]: the doc's full text is stored. *)
let reads ~has_text : Task.kind -> resource list = function
  | Task.Extract        -> [Source_copy; Work_dir]   (* pdftotext writes into the work dir *)
  | Task.Render         -> [Source_copy]             (* counts the pages *)
  | Task.OcrPage _      -> [Source_copy; Work_dir; Page_texts]
                           (* renders its page from the PDF; its completion
                              check reads every page text *)
  | Task.CompileChunk _
  | Task.Synthesize _
  | Task.TrialCompile _
  | Task.TrialSynthesize _ -> if has_text then [] else [Page_texts]   (* the text so far *)
  | Task.GenerateDweet _
  | Task.Embed
  | Task.TrialPost _    -> []                        (* only its POI *)

type strength = Weak | Strong   (* ordered: Weak < Strong *)

let root_strength : Task.Status.t -> strength option = function
  | Task.Status.Pending | Task.Status.Running | Task.Status.Failed -> Some Strong
  | Task.Status.Cancelled -> Some Weak
  | Task.Status.Done      -> None

(* What of a doc must be kept. *)
type live = {
  source_copy : bool;
  work_dir    : bool;
  page_texts  : bool;
}

let nothing = { source_copy = false; work_dir = false; page_texts = false }

(* Trace a doc's roots: each resource's strongest reference decides,
   by the resource's [keep] class. *)
let of_roots ~has_text (roots : (Task.kind * Task.Status.t) list) =
  (* the strongest reference to [r] among the roots that read it *)
  let strongest r =
    roots
    |> List.filter (fun (kind, _) -> List.mem r (reads ~has_text kind))
    |> List.map (fun (_, status) -> root_strength status)
    |> List.fold_left max None
  in
  let kept r =
    match keep_of r, strongest r with
    | Cache, Some Strong -> true
    | Record, Some _ -> true
    | _ -> false
  in
  { source_copy = kept Source_copy
  ; work_dir    = kept Work_dir
  ; page_texts  = kept Page_texts
  }

let trace_rows (rows : Store.root_task list) =
  let root (r : Store.root_task) = (r.rt_kind, r.rt_status) in
  match rows with
  | [] -> nothing
  | first :: _ -> of_roots ~has_text:first.rt_has_text (List.map root rows)

(* One doc. *)
let trace store hash = trace_rows (Store.root_tasks ~hash store)

(* Every doc with a root, in one pass over the task table.  A doc absent
   from the result has nothing live. *)
let trace_all store =
  let by_hash : (doc_hash, Store.root_task list) Hashtbl.t = Hashtbl.create 64 in
  let add (r : Store.root_task) =
    let rows = Option.value ~default:[] (Hashtbl.find_opt by_hash r.rt_hash) in
    Hashtbl.replace by_hash r.rt_hash (r :: rows)
  in
  List.iter add (Store.root_tasks store);
  let live = Hashtbl.create (Hashtbl.length by_hash) in
  Hashtbl.iter (fun hash rows -> Hashtbl.replace live hash (trace_rows rows)) by_hash;
  live

let lookup live hash =
  Hashtbl.find_opt live hash
  |> Option.value ~default:nothing
