(* The collector: deletes what Liveness says nothing will read again.

   It has no rules of its own — every decision is [Liveness.trace] — only
   the places to look:
   - [collect]: one doc, right after one of its tasks finishes or the doc is
     removed (whatever that task or the doc held may have just died);
   - [sweep]: everything, now and then — leftovers of crashes, files no
     entry refers to (interrupted downloads, stale versions), caches of
     sources no longer configured.

   Only files under the tmp dir and the sources' own cache dirs are ever
   deleted — never a file a dir: source watches. *)

open Types

type stats = {
  mutable docs  : int;   (* docs collected right after their tasks *)
  mutable files : int;   (* files and dirs deleted *)
  mutable bytes : int;
  mutable pages : int;   (* OCR page texts deleted *)
  mutable db_bytes : int;  (* returned to the disk from the database file *)
  mutable evicted : int;   (* removed docs deleted for good *)
}

let zero () = { docs = 0; files = 0; bytes = 0; pages = 0; db_bytes = 0; evicted = 0 }

type t = {
  store       : Store.t;
  tmp_dir     : string;        (* work dirs, one per doc hash *)
  mutable cache_dirs : string list;   (* the watched sources' cache dirs *)
  cache_roots : string list;   (* parents of every source's cache dir *)
  collected   : stats;         (* by [collect], since the last [take_collected] *)
}

let create ~store ~tmp_dir ~cache_dirs ~cache_roots =
  { store; tmp_dir; cache_dirs; cache_roots; collected = zero () }

(* When a source is added or removed. *)
let set_cache_dirs t dirs = t.cache_dirs <- dirs

(* What [collect] freed since the last call; resets it. *)
let take_collected t =
  let c = { t.collected with docs = t.collected.docs } in
  t.collected.docs <- 0; t.collected.files <- 0; t.collected.bytes <- 0; t.collected.pages <- 0;
  t.collected.db_bytes <- 0; t.collected.evicted <- 0;
  c

let in_cache_dirs t path =
  List.exists (fun d -> String.starts_with ~prefix:(d ^ "/") path) t.cache_dirs

let drop (st : stats) path =
  if Sys.file_exists path then begin
    st.bytes <- st.bytes + Util.remove_tree path;
    st.files <- st.files + 1
  end

let work_dir t (DocHash h) = Filename.concat t.tmp_dir h

(* Delete a doc's resources that [live] doesn't keep.  [copies]: its local
   copies (only those in a source's cache dir are ever touched). *)
let apply t (st : stats) ~doc_id ~copies hash (live : Liveness.live) =
  if not live.work_dir then drop st (work_dir t hash);
  if not live.page_texts then st.pages <- st.pages + Store.delete_doc_pages t.store doc_id;
  if not live.source_copy then
    List.iter (fun p -> if in_cache_dirs t p then drop st p) copies

(* One doc.  [also]: copies no longer recorded as source entries (an entry
   that just disappeared from its source). *)
let collect ?(also = []) t ~doc_id hash =
  apply t t.collected ~doc_id ~copies:(also @ Store.entry_paths t.store hash) hash
    (Liveness.trace t.store hash);
  t.collected.docs <- t.collected.docs + 1

(* How long a removed doc that nothing refers to is kept: if its content
   comes back within it, it resumes where it stopped. *)
let removed_doc_grace = 7. *. 86400.

(* Everything.  A cached file no entry refers to is deleted once older than
   [grace] seconds: a download in progress is not registered yet. *)
let sweep t ~grace =
  let st = zero () in
  (* removed docs nothing refers to, once removed long enough that their
     source isn't just briefly away (an unmounted folder, a failed listing):
     first, so what they held is collected below *)
  st.evicted <- Store.evict_removed_docs t.store
                  ~before:(Unix.gettimeofday () -. removed_doc_grace);
  let live = Liveness.trace_all t.store in
  let ls dir = try Array.to_list (Sys.readdir dir) with Sys_error _ -> [] in
  let now = Unix.gettimeofday () in
  let old_enough p = match Unix.lstat p with
    | { Unix.st_mtime; _ } -> now -. st_mtime > grace
    | exception Unix.Unix_error _ -> false in
  (* work dirs: named by doc hash *)
  List.iter (fun h ->
    if not (Liveness.lookup live (DocHash h)).work_dir then drop st (Filename.concat t.tmp_dir h))
    (ls t.tmp_dir);
  (* OCR page texts *)
  List.iter (fun (doc_id, hash) ->
    if not (Liveness.lookup live hash).page_texts then
      st.pages <- st.pages + Store.delete_doc_pages t.store doc_id)
    (Store.docs_with_pages t.store);
  (* cached copies: by the doc they hold, or orphans *)
  let owners = Hashtbl.create 64 in
  List.iter (fun (p, h) -> Hashtbl.replace owners p h) (Store.entry_owners t.store);
  List.iter (fun dir ->
    List.iter (fun f ->
      let p = Filename.concat dir f in
      match Hashtbl.find_opt owners p with
      | Some h -> if not (Liveness.lookup live h).source_copy then drop st p
      | None   -> if old_enough p then drop st p) (ls dir)) t.cache_dirs;
  (* caches of sources no longer configured *)
  List.iter (fun root ->
    List.iter (fun sub ->
      let p = Filename.concat root sub in
      if not (List.mem p t.cache_dirs) then drop st p) (ls root)) t.cache_roots;
  (* the database file: once over a quarter of it is free, give some back
     — 8 MB per sweep, a step of ~20 ms even when the file is fragmented *)
  let free, all = Store.db_pages t.store in
  if free * 4 > all then st.db_bytes <- Store.reclaim_free_space t.store ~max_pages:2048;
  st
