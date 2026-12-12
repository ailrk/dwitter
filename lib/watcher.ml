open Types

(* --- Sources -> docs ---
   The content hash is a doc's identity; a source entry (file, S3 key,
   article) is just a place currently holding some content.  Every source
   runs its own loop at its own interval; all of them feed one registry of
   holders, so the same content found in two sources is one doc, and
   content moving between sources is a rename, not a delete + add.

   Per entry we remember the fingerprint (size+mtime / ETag) and hash we
   last saw.  For sources that [settle] (folders), a new or changed
   fingerprint is only hashed once it is unchanged across two of its
   source's scans, so a file still being copied is never read half-written.
   Every change then reduces to "hash gained a holder" / "hash lost a
   holder".

   The watcher keeps the docs table in step (registering, renaming,
   removing and reviving docs); what that means for queued work is left to
   the pipeline, through [hooks]. *)

(* SHA-256 of the file's bytes, streamed in a systhread so hashing a large
   PDF doesn't stall the event loop (HTTP server included).
   Raises Sys_error if the file can't be read. *)
let hash_file path =
  Eio_unix.run_in_systhread (fun () ->
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      let buf = Bytes.create 65536 in
      let rec go ctx =
        match input ic buf 0 (Bytes.length buf) with
        | 0 -> ctx
        | n -> go (Digestif.SHA256.feed_bytes ctx ~len:n buf)
      in
      DocHash Digestif.SHA256.(to_hex (get (go empty)))))

type hooks = {
  log      : string -> string -> string -> unit;     (* name, tag, message *)
  queue    : doc -> int -> unit;                      (* a new doc: start its work *)
  requeue  : int -> Task.t list -> unit;              (* a revived doc's tasks *)
  drop     : int -> doc_hash -> also:string list -> unit;
  (* a removed doc: drop its queued work and its files; [also]: local
     copies no longer listed in source_entries *)
}

type held = {
  key  : string;          (* source name + entry id: unique across sources *)
  src  : Source.t;
  eid  : string;          (* entry id within its source *)
  name : string;
  fp   : string;
  hash : doc_hash;
  path : string;
}

(* A running source loop: resolve [stop] to end it; [stopped] resolves once
   it has (no scan of it is in progress any more). *)
type loop = {
  stop    : unit Eio.Promise.u;
  stopped : unit Eio.Promise.t;
}

type t = {
  store          : Store.t;
  mutable sources : Source.t list;   (* changed by [add_source] / [remove_source] *)
  mutable spawn  : Source.t -> unit;          (* start a source's loop; set by [run] *)
  loops          : (string, loop) Hashtbl.t;   (* source name -> its loop *)
  hooks          : hooks;
  status         : source_status list ref;      (* for the admin UI *)
  tracked        : (string, held) Hashtbl.t;
  (* key -> fingerprint of entries still settling *)
  pending        : (string, string) Hashtbl.t;
  (* Holders that disappeared, with their age in their source's scans.  A
     loss is only acted on once no new entry is still settling (or after a
     few scans), so a rename — old path gone now, new path hashed a scan
     later — never looks like a removal. *)
  orphans        : (string, held * int) Hashtbl.t;
  scans          : (string, int) Hashtbl.t;     (* source -> successful scans *)
  mutable reconciled : bool;
  (* Registrations happen one at a time — across all sources — so [gained]'s
     look at the other holders of a hash never interleaves with another. *)
  register_mutex : Eio.Mutex.t;
}

let orphan_max_age = 3

(* Downloads + hashes in flight per scan of one source. *)
let fetch_concurrency = 4

(* A source is its name within its workspace (two workspaces may watch the
   same folder); an entry is its id within its source. *)
let source_key (src : Source.t) = let (WorkspaceId w) = src.workspace in string_of_int w ^ "\000" ^ src.name
let key_of src id = source_key src ^ "\000" ^ id
let same_source (a : Source.t) (b : Source.t) = source_key a = source_key b

(* Every change to [tracked] is mirrored in the source_entries table, and
   [tracked] starts from it: after a restart an unchanged entry is neither
   downloaded nor hashed again. *)
let track t (h : held) =
  Hashtbl.replace t.tracked h.key h;
  Store.save_source_entry t.store ~workspace:h.src.workspace ~source:h.src.name
    { se_id = h.eid; se_name = h.name; se_fingerprint = h.fp; se_hash = h.hash; se_path = h.path }

let untrack t (h : held) =
  Hashtbl.remove t.tracked h.key;
  Store.delete_source_entry t.store ~workspace:h.src.workspace ~source:h.src.name ~entry_id:h.eid

(* The entries holding [h]'s content in [h]'s workspace: one doc's places. *)
let holders t (h : held) =
  Hashtbl.fold (fun _ (o : held) acc ->
    if o.hash = h.hash && o.src.workspace = h.src.workspace then o :: acc else acc) t.tracked []

let status_of (src : Source.t) = {
  src_name = src.name; src_workspace = src.workspace; src_interval = src.poll_interval;
  src_keeps = src.on_disappear = Source.Keep;
  src_entries = 0; src_last_ok = 0.0; src_error = ""; src_upload = src.upload }

let create ~store ~sources ~status ~hooks =
  let t = { store; sources; hooks; status; spawn = ignore; loops = Hashtbl.create 4;
            tracked = Hashtbl.create 64; pending = Hashtbl.create 16;
            orphans = Hashtbl.create 16; scans = Hashtbl.create 4;
            reconciled = false; register_mutex = Eio.Mutex.create () } in
  Store.delete_source_entries_except store
    ~sources:(List.map (fun (b : Source.t) -> (b.workspace, b.name)) sources);
  (* start from what we knew at the last run *)
  List.iter (fun (src : Source.t) ->
    List.iter (fun (e : Store.source_entry) ->
      let key = key_of src e.se_id in
      Hashtbl.replace t.tracked key
        { key; src; eid = e.se_id; name = e.se_name; fp = e.se_fingerprint;
          hash = e.se_hash; path = e.se_path })
      (Store.load_source_entries store ~workspace:src.workspace ~source:src.name)) sources;
  status := List.map status_of sources;
  t

let set_status t (src : Source.t) f =
  t.status := List.map (fun (st : source_status) ->
    if st.src_name = src.name && st.src_workspace = src.workspace then f st else st) !(t.status)

(* Errors are per entry: one unreadable / vanished file is logged and
   retried on the next scan, never fatal to the watcher. *)
let guarded t label f =
  match f () with
  | () -> ()
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn ->
    t.hooks.log label "watcher" (Printf.sprintf "skipped, will retry: %s" (Printexc.to_string exn))

let revive t doc_id name =
  let tasks = Store.revive_doc t.store doc_id in
  t.hooks.requeue doc_id tasks;
  t.hooks.log name "restored" (Printf.sprintf "source is back, %d tasks requeued" (List.length tasks))

(* [held] now holds its hash: register the doc, follow a rename, queue work. *)
let gained t (held : held) =
  let store = t.store and name = held.name in
  let doc  = { file_name = name; file_path = held.path; hash = held.hash } in
  let workspace = held.src.workspace in
  Store.insert_doc store ~workspace ~source:held.src.name doc;
  match Store.get_doc_id store ~workspace held.hash with
  | None -> ()
  | Some doc_id ->
    (* Identical copies keep the first-seen location; only move the doc
       when its recorded location no longer holds this content. *)
    (match Store.get_doc_by_id store doc_id with
     | Some cur when cur.file_path <> held.path
                  && not (List.exists (fun (h : held) -> h.path = cur.file_path)
                            (holders t held)) ->
       Store.set_doc_location store doc_id ~source:held.src.name
         ~file_name:name ~file_path:held.path;
       t.hooks.log name "renamed"
         (if cur.file_name <> name then "from " ^ cur.file_name
          else "moved, now in " ^ held.src.name)
     | _ -> ());
    if Store.get_doc_status store doc_id = Some Doc_status.Removed then revive t doc_id name;
    if not (Store.any_task_exists store doc_id) then begin
      let size = (try (Unix.stat held.path).st_size with _ -> 0) in
      Store.start_pass store doc_id;
      t.hooks.queue doc doc_id;
      Store.update_doc_status store doc_id Doc_status.Processing;
      t.hooks.log name "queued" (Printf.sprintf "%s from %s" (Util.fmt_size size) held.src.name)
    end

(* No source holds this content any more: stop working on it.  Posts, POIs
   and syntheses stay; [revive] undoes this if the content comes back. *)
let remove_doc ?(also = []) t doc_id name =
  if Store.get_doc_status t.store doc_id <> Some Doc_status.Removed then begin
    let n = Store.mark_doc_removed t.store doc_id in
    (match Store.get_doc_by_id t.store doc_id with
     | Some d -> t.hooks.drop doc_id d.hash ~also
     | None -> ());
    t.hooks.log name "removed" (Printf.sprintf "source gone, %d tasks cancelled" n)
  end

(* [held] no longer holds its hash (removed, or its content changed). *)
let lost t (held : held) =
  match Store.get_doc_id t.store ~workspace:held.src.workspace held.hash with
  | None -> ()
  | Some doc_id ->
    match Store.get_doc_by_id t.store doc_id, holders t held with
    | None, _ -> ()
    | Some cur, [] -> remove_doc ~also:[held.path] t doc_id cur.file_name
    | Some cur, other :: _ when cur.file_path = held.path ->
      Store.set_doc_location t.store doc_id ~source:other.src.name
        ~file_name:other.name ~file_path:other.path;
      t.hooks.log other.name "renamed"
        (if cur.file_name <> other.name then "from " ^ cur.file_name
         else Printf.sprintf "moved from %s to %s" held.src.name other.src.name)
    | Some _, _ -> ()

(* Startup: once every source has listed successfully and new entries have
   settled, a doc whose content nothing holds was removed while we were
   down — if its source mirrors its listing, or is no longer configured.
   Docs of [Keep] sources stay (their entries age out of the listing). *)
let reconcile t =
  let held = Hashtbl.create (Hashtbl.length t.tracked) in
  Hashtbl.iter (fun _ (h : held) -> Hashtbl.replace held (h.src.workspace, h.hash) ()) t.tracked;
  let policy workspace name = List.find_map (fun (b : Source.t) ->
    if b.workspace = workspace && b.name = name then Some b.on_disappear else None) t.sources in
  List.iter (fun (doc_id, workspace, hash, source) ->
    if not (Hashtbl.mem held (workspace, hash)) && policy workspace source <> Some Source.Keep then
      guarded t "(startup)" (fun () ->
        match Store.get_doc_by_id t.store doc_id with
        | Some d -> remove_doc t doc_id d.file_name
        | None -> ())) (Store.live_docs t.store);
  t.reconciled <- true

let maybe_reconcile t =
  let count (b : Source.t) = Option.value ~default:0 (Hashtbl.find_opt t.scans (source_key b)) in
  if not t.reconciled
  && List.for_all (fun b -> count b >= 1) t.sources
  && (Hashtbl.length t.pending = 0 || List.for_all (fun b -> count b >= orphan_max_age) t.sources)
  then reconcile t

let scan t (src : Source.t) =
  match src.list_docs () with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn ->
    (* A failed listing says nothing about what was deleted: keep state. *)
    let msg = Printexc.to_string exn in
    set_status t src (fun st -> { st with src_error = msg });
    t.hooks.log ("(" ^ src.name ^ ")") "list" (Printf.sprintf "ERROR: %s" msg)
  | entries ->
    set_status t src (fun st -> { st with src_entries = List.length entries;
                                          src_last_ok = Unix.gettimeofday ();
                                          src_error = "" });
    let mine (h : held) = same_source h.src src in
    let listed = Hashtbl.create (List.length entries) in
    List.iter (fun (e : Source.entry) -> Hashtbl.replace listed (key_of src e.id) ()) entries;
    (* entries gone from the listing: lost (Mirror), or simply kept (Keep) *)
    if src.on_disappear = Source.Mirror then begin
      let gone = Hashtbl.fold (fun key h acc ->
        if mine h && not (Hashtbl.mem listed key) then h :: acc else acc) t.tracked [] in
      List.iter (fun (h : held) ->
        untrack t h;
        Hashtbl.replace t.orphans h.key (h, 0)) gone
    end;
    Hashtbl.filter_map_inplace (fun key fp ->
      if String.starts_with ~prefix:(source_key src ^ "\000") key && not (Hashtbl.mem listed key)
      then None else Some fp) t.pending;
    let ready = List.filter_map (fun (e : Source.entry) ->
      let key = key_of src e.id in
      match Hashtbl.find_opt t.tracked key with
      | Some h when h.fp = e.fingerprint ->
        (* unchanged at the source.  A missing local copy (collected, or
           the cache cleared) is fetched again only while a task that will
           run reads it (Liveness) — otherwise a waiting task would never
           resume, but a finished doc must not be re-downloaded. *)
        if Sys.file_exists h.path || not (Liveness.trace t.store h.hash).source_copy then None
        else Some (e, Some h)
      | _ when src.settle && Hashtbl.find_opt t.pending key <> Some e.fingerprint ->
        Hashtbl.replace t.pending key e.fingerprint;   (* new/changed: settle first *)
        None
      | prev -> Some (e, prev)) entries in
    (* Settled entries are downloaded and hashed [fetch_concurrency] at a
       time (both run off the event loop), each registered as soon as it is
       ready. *)
    Eio.Fiber.List.iter ~max_fibers:fetch_concurrency (fun ((e : Source.entry), prev) ->
      guarded t e.name (fun () ->
        let path = src.fetch_doc e in
        let key  = key_of src e.id in
        let held = { key; src; eid = e.id; name = e.name; fp = e.fingerprint;
                     hash = hash_file path; path } in
        Util.with_mutex t.register_mutex (fun () ->
          track t held;
          Hashtbl.remove t.pending key;
          gained t held;
          match prev with
          | Some (old : held) when old.hash <> held.hash ->
            Hashtbl.replace t.orphans ("~" ^ old.key) (old, 0)
          | _ -> ()))
    ) ready;
    Util.with_mutex t.register_mutex (fun () ->
      let settled = Hashtbl.length t.pending = 0 in
      let due = Hashtbl.fold (fun k ((h : held), age) acc ->
        if mine h && (settled || age + 1 >= orphan_max_age) then (k, h) :: acc else acc)
        t.orphans [] in
      Hashtbl.filter_map_inplace (fun _ ((h : held), age) ->
        Some (h, if mine h then age + 1 else age)) t.orphans;
      List.iter (fun (k, (h : held)) ->
        Hashtbl.remove t.orphans k;
        guarded t h.name (fun () -> lost t h)) due;
      Hashtbl.replace t.scans (source_key src)
        (1 + Option.value ~default:0 (Hashtbl.find_opt t.scans (source_key src)));
      maybe_reconcile t)

(* One loop per source, each at its own interval; no scans while paused.
   Sources added later get theirs then ([spawn]). *)
let run t ~clock ~paused =
  Eio.Switch.run @@ fun sw ->
  t.spawn <- (fun (src : Source.t) ->
    let until_stop, stop = Eio.Promise.create () in
    let stopped, finished = Eio.Promise.create () in
    Hashtbl.replace t.loops (source_key src) { stop; stopped };
    Eio.Fiber.fork ~sw (fun () ->
      Fun.protect ~finally:(fun () -> Eio.Promise.resolve finished ()) (fun () ->
        Eio.Fiber.first (fun () -> Eio.Promise.await until_stop) (fun () ->
          let rec loop () =
            if not !paused then guarded t ("(" ^ src.name ^ ")") (fun () -> scan t src);
            Eio.Time.sleep clock src.poll_interval;
            loop ()
          in
          loop ()))));
  List.iter t.spawn t.sources;
  Eio.Fiber.await_cancel ()

let sources t = t.sources

(* Watch one more source, from now on. *)
let add_source t (src : Source.t) =
  if List.exists (same_source src) t.sources then
    Error (src.name ^ " is already watched")
  else begin
    t.sources <- t.sources @ [src];
    t.status := !(t.status) @ [status_of src];
    t.spawn src;
    t.hooks.log ("(" ^ src.name ^ ")") "added" "watching";
    Ok ()
  end

(* Stop watching a source: as if it were no longer configured.  Its loop is
   stopped first (and any scan of it finished), then each entry it held is
   lost — a doc no other source holds is removed; its posts stay, and it
   comes back if a source holds its content again. *)
let remove_source t ~workspace name =
  match List.find_opt (fun (b : Source.t) -> b.workspace = workspace && b.name = name) t.sources with
  | None -> false
  | Some src ->
    let key = source_key src in
    (match Hashtbl.find_opt t.loops key with
     | Some l ->
       Hashtbl.remove t.loops key;
       Eio.Promise.resolve l.stop ();
       Eio.Promise.await l.stopped
     | None -> ());
    t.sources <- List.filter (fun b -> not (same_source b src)) t.sources;
    t.status := List.filter (fun st -> not (st.src_name = name && st.src_workspace = workspace)) !(t.status);
    Util.with_mutex t.register_mutex (fun () ->
      let mine (h : held) = same_source h.src src in
      let prefix = key ^ "\000" in   (* [pending] is keyed by [key_of] *)
      Hashtbl.filter_map_inplace (fun k fp ->
        if String.starts_with ~prefix k then None else Some fp) t.pending;
      Hashtbl.remove t.scans key;
      let held = Hashtbl.fold (fun _ h acc -> if mine h then h :: acc else acc) t.tracked [] in
      let orphaned = Hashtbl.fold (fun _ (h, _) acc -> if mine h then h :: acc else acc) t.orphans [] in
      Hashtbl.filter_map_inplace (fun _ ((h, _) as o) -> if mine h then None else Some o) t.orphans;
      List.iter (untrack t) held;
      List.iter (fun (h : held) -> guarded t h.name (fun () -> lost t h)) (held @ orphaned));
    t.hooks.log ("(" ^ name ^ ")") "removed" "no longer watched";
    true
