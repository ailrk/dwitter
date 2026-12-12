open Types
open Util

(* --- Priority queue with round-robin scheduling ---
   by_doc is both the task store and the serving order: list position = next-to-serve. *)

module PQueue = struct
  type t = {
    mutable by_doc : (int * Task.t list) list;
    mutable boosts : (int * Boost.t) list;   (* docs that aren't Normal *)
    parked         : (int, Task.t list) Hashtbl.t;   (* docs set aside, see [park] *)
    strategy       : Types.strategy ref;
    mutex          : Eio.Mutex.t;
    pushed         : Eio.Condition.t;   (* broadcast whenever tasks are added *)
  }

  let create ~strategy =
    { by_doc = []; boosts = []; parked = Hashtbl.create 8; strategy; mutex = Eio.Mutex.create ();
      pushed = Eio.Condition.create () }

  let boost q d = Option.value ~default:Boost.Normal (List.assoc_opt d q.boosts)

  (* 0 = Up, 1 = Normal, 2 = Down: lower is served first *)
  let tier q d = Boost.to_int (boost q d) + 1

  let push_many q doc_id items =
    if items <> [] then
    with_mutex q.mutex (fun () ->
      match List.assoc_opt doc_id q.by_doc with
      | Some tasks ->
        q.by_doc <- List.map (fun (d, ts) -> if d = doc_id then (d, tasks @ items) else (d, ts)) q.by_doc
      | None ->
        let entry = (doc_id, items) in
        if tier q doc_id = 0 then q.by_doc <- entry :: q.by_doc
        else                       q.by_doc <- q.by_doc @ [entry]);
    if items <> [] then Eio.Condition.broadcast q.pushed

  let push q doc_id item = push_many q doc_id [item]

  (* Every pop takes an [accept] predicate: runners only take tasks they can
     run (LLM tasks on an LLM slot, local tasks on a local runner).  Each
     strategy below only considers docs that have an accepted task, and
     within a doc only accepted tasks. *)

  (* Within a doc, the accepted task with the best [Task.stage_priority]. *)
  let best_first ~accept tasks =
    let prio t = Task.stage_priority t.Task.kind in
    let bp = List.fold_left (fun m t -> if accept t then min m (prio t) else m) max_int tasks in
    if bp = max_int then None
    else
      let rec take acc = function
        | [] -> None
        | t :: rest when accept t && prio t = bp -> Some (t, List.rev_append acc rest)
        | t :: rest -> take (t :: acc) rest
      in
      take [] tasks

  let has ~accept tasks = List.exists accept tasks

  (* Replace a doc's task list (dropping the doc when it becomes empty),
     keeping its position. *)
  let set_tasks_locked q doc_id remaining =
    q.by_doc <- if remaining = [] then List.remove_assoc doc_id q.by_doc
                else List.map (fun (d, ts) -> if d = doc_id then (d, remaining) else (d, ts)) q.by_doc

  (* For Spread: tier-aware round-robin — cycle within the best tier before lower
     tiers; the served doc moves to the back *)
  let spread_pop_locked ~accept q =
    let min_t = List.fold_left
      (fun acc (d, ts) -> if has ~accept ts then min acc (tier q d) else acc) 3 q.by_doc in
    if min_t = 3 then None
    else
      let rec scan prefix = function
        | [] -> None
        | (doc_id, tasks) :: rest when tier q doc_id = min_t && has ~accept tasks ->
          (match best_first ~accept tasks with
           | None -> None
           | Some (item, remaining) ->
             q.by_doc <- List.rev_append prefix
               (if remaining = [] then rest else rest @ [(doc_id, remaining)]);
             Some item)
        | entry :: rest -> scan (entry :: prefix) rest
      in
      scan [] q.by_doc

  let try_pop_locked ~accept q =
    match !(q.strategy) with

    | Types.Spread -> spread_pop_locked ~accept q

    | Types.Random ->
      let min_t = List.fold_left
        (fun acc (d, ts) -> if has ~accept ts then min acc (tier q d) else acc) 3 q.by_doc in
      if min_t = 3 then None
      else
        let eligible = List.filter (fun (d, ts) -> has ~accept ts && tier q d = min_t) q.by_doc in
        let (doc_id, tasks) = List.nth eligible (Random.int (List.length eligible)) in
        Option.map (fun (item, remaining) -> set_tasks_locked q doc_id remaining; item)
          (best_first ~accept tasks)

    | Types.Synthesis ->
      q.by_doc <- List.stable_sort (fun (da, _) (db, _) ->
        compare (tier q da) (tier q db)) q.by_doc;
      let is_synth t = accept t && (match t.Task.kind with
        | Task.Synthesize _ -> true | _ -> false) in
      (match List.find_map (fun (doc_id, tasks) ->
         Option.map (fun r -> (doc_id, r)) (best_first ~accept:is_synth tasks)) q.by_doc with
       | Some (doc_id, (item, remaining)) -> set_tasks_locked q doc_id remaining; Some item
       | None -> spread_pop_locked ~accept q)

  (* Block until an accepted task is available (woken by pushes). *)
  let pop ?(accept = fun _ -> true) q =
    with_mutex q.mutex (fun () ->
      let rec loop () =
        match try_pop_locked ~accept q with
        | Some x -> x
        | None   -> Eio.Condition.await q.pushed q.mutex; loop ()
      in
      loop ())

  (* Up also moves the doc to the front (the latest bumped goes first among
     the Up docs), Down to the back. *)
  let set_boost q doc_id (b : Boost.t) =
    with_mutex q.mutex (fun () ->
      q.boosts <- List.remove_assoc doc_id q.boosts;
      if b <> Boost.Normal then q.boosts <- (doc_id, b) :: q.boosts;
      match List.assoc_opt doc_id q.by_doc, b with
      | Some tasks, Boost.Up ->
        q.by_doc <- (doc_id, tasks) :: List.remove_assoc doc_id q.by_doc
      | Some tasks, Boost.Down ->
        q.by_doc <- List.remove_assoc doc_id q.by_doc @ [(doc_id, tasks)]
      | _ -> ())

  (* Drop every queued task of a doc (it was removed). *)
  let remove_doc q doc_id =
    with_mutex q.mutex (fun () ->
      q.by_doc <- List.remove_assoc doc_id q.by_doc;
      Hashtbl.remove q.parked doc_id)

  (* Set a doc aside: its queued tasks, plus [tasks], leave the serving
     order until [unpark].  For a doc none of whose tasks can run yet (its
     source file is missing), so its tasks aren't popped and failed one by
     one.  Tasks of a parked doc arriving later (a retry after its backoff)
     still queue normally; if they can't run either, they join it here.
     True when the doc wasn't parked yet. *)
  let park q doc_id tasks =
    with_mutex q.mutex (fun () ->
      let queued = Option.value ~default:[] (List.assoc_opt doc_id q.by_doc) in
      q.by_doc <- List.remove_assoc doc_id q.by_doc;
      let first = not (Hashtbl.mem q.parked doc_id) in
      let prev = Option.value ~default:[] (Hashtbl.find_opt q.parked doc_id) in
      Hashtbl.replace q.parked doc_id (prev @ tasks @ queued);
      first)

  let unpark q doc_id =
    let tasks = with_mutex q.mutex (fun () ->
      let ts = Option.value ~default:[] (Hashtbl.find_opt q.parked doc_id) in
      Hashtbl.remove q.parked doc_id;
      ts) in
    push_many q doc_id tasks


  let bulk_load q items =
    let tbl = Hashtbl.create 128 in
    List.iter (fun (doc_id, task) ->
      let cur = try Hashtbl.find tbl doc_id with Not_found -> [] in
      Hashtbl.replace tbl doc_id (task :: cur)
    ) items;
    with_mutex q.mutex (fun () ->
      q.by_doc <- Hashtbl.fold (fun doc_id tasks acc ->
        (doc_id, List.rev tasks) :: acc) tbl []);
    Eio.Condition.broadcast q.pushed
end

(* --- Logging --- *)

let short name =
  let s = Filename.remove_extension name in
  Util.truncate_display s 36 "..."

let pad36 s =
  let w = Util.display_width s in
  if w >= 36 then s else s ^ String.make (36 - w) ' '

(* An LLM slot runs requests for one backend (its url, model and options):
   one slot per unit of backend concurrency, each with its own runner. *)
let llm_slots (cfg : Types.config) =
  List.concat_map (fun (b : Types.llm_backend) ->
    List.init b.concurrency (Fun.const b)
  ) cfg.llm_backends

let list_remove_one x lst =
  let rec go acc = function
    | []            -> List.rev acc
    | h :: t when h = x -> List.rev_append acc t
    | h :: t        -> go (h :: acc) t
  in
  go [] lst

(* --- Circuit breaker, one per backend URL ---
   Closed: requests flow.  After [threshold] consecutive [Llm.Unavailable]
   errors it opens: the backend's slots are withheld for [cooldown] seconds.
   Then one runner gets to send a probe — success closes the breaker,
   failure reopens it with the cooldown doubled (up to [max_cooldown]).
   Any reply at all (even an unparseable one) counts as the server being up. *)
module Breaker = struct
  type backend = {
    mutable fails      : int;
    mutable open_until : float option;
    mutable cooldown   : float;
    mutable prober     : int option;   (* runner holding the half-open probe *)
    mutable reason     : string;
  }

  type t = {
    backends : (string, backend) Hashtbl.t;
    log      : string -> string -> unit;           (* url -> message *)
    publish  : (string * string) list -> unit;     (* url -> state, for the UI *)
  }

  let threshold     = 3
  let base_cooldown = 10.0
  let max_cooldown  = 300.0

  let create ~urls ~log ~publish =
    let backends = Hashtbl.create 4 in
    List.iter (fun u ->
      if not (Hashtbl.mem backends u) then
        Hashtbl.replace backends u
          { fails = 0; open_until = None; cooldown = base_cooldown; prober = None; reason = "" })
      urls;
    let t = { backends; log; publish } in
    t

  let snapshot t =
    Hashtbl.fold (fun url b acc ->
      let st = match b.open_until with
        | None -> "up"
        | Some u ->
          let left = u -. Unix.gettimeofday () in
          if b.prober <> None then "probing"
          else if left > 0. then Printf.sprintf "down, retry in %.0fs: %s" left b.reason
          else "down, probe pending: " ^ b.reason
      in
      (url, st) :: acc) t.backends []
    |> List.sort compare

  let publish t = t.publish (snapshot t)

  (* May [runner] send a request to [url] now?  [`Wait d]: ask again in [d]
     seconds.  Once the cooldown is over, the first runner to ask becomes the
     prober; the rest wait for its result. *)
  let admit t url ~runner =
    match Hashtbl.find_opt t.backends url with
    | None -> `Go
    | Some b ->
      match b.open_until with
      | None -> `Go
      | Some u ->
        let now = Unix.gettimeofday () in
        if now < u then `Wait (u -. now)
        else match b.prober with
          | Some r when r = runner -> `Go
          | Some _ -> `Wait 1.0
          | None -> b.prober <- Some runner; publish t; `Go

  let success t url =
    match Hashtbl.find_opt t.backends url with
    | None -> ()
    | Some b ->
      let was_open = b.open_until <> None in
      b.fails <- 0; b.open_until <- None; b.prober <- None; b.cooldown <- base_cooldown;
      if was_open then (t.log url "back up, resuming"; publish t)

  let failure t url reason =
    match Hashtbl.find_opt t.backends url with
    | None -> ()
    | Some b ->
      b.fails <- b.fails + 1;
      b.reason <- reason;
      let now = Unix.gettimeofday () in
      if b.prober <> None then begin
        b.prober <- None;
        b.cooldown <- Float.min max_cooldown (b.cooldown *. 2.);
        b.open_until <- Some (now +. b.cooldown);
        t.log url (Printf.sprintf "still down, next probe in %.0fs: %s" b.cooldown reason);
        publish t
      end else if b.open_until = None && b.fails >= threshold then begin
        b.open_until <- Some (now +. b.cooldown);
        t.log url (Printf.sprintf "down after %d failures, pausing %.0fs: %s"
                     b.fails b.cooldown reason);
        publish t
      end

  (* [runner] gives up its probe without sending it: let someone else probe. *)
  let abort t url ~runner =
    match Hashtbl.find_opt t.backends url with
    | Some b when b.prober = Some runner -> b.prober <- None
    | _ -> ()

  (* Should [runner] hold off sending to [url]?  (open, and not its probe) *)
  let blocked t url ~runner =
    match Hashtbl.find_opt t.backends url with
    | Some { open_until = Some _; prober; _ } -> prober <> Some runner
    | _ -> false
end

let log ~log_fn doc_name kind_tag msg =
  let doc = short doc_name in
  Printf.printf "  %s  %-14s  %s\n%!" (pad36 doc) kind_tag msg;
  log_fn { Types.log_doc = doc; log_tag = kind_tag; log_msg = msg }

(* --- Utility --- *)

let enqueue store queue (doc : doc) doc_id kind =
  let id = Store.insert_task store ~doc_id ~kind in
  PQueue.push queue doc_id { Task.id; doc; doc_id; kind }

(* Persist all tasks in one transaction, then make them visible to workers.
   Pushing only after COMMIT means the queue never holds rolled-back ids. *)
let enqueue_many store queue (doc : doc) doc_id kinds =
  let ids = Store.insert_tasks store ~doc_id kinds in
  PQueue.push_many queue doc_id
    (List.map2 (fun id kind -> { Task.id; doc; doc_id; kind }) ids kinds)

(* Compile tasks for chunks [from] .. (length chunks - 1). *)
let compile_kinds ?(from = 0) chunks =
  List.init (max 0 (List.length chunks - from)) (fun i -> Task.CompileChunk { chunk_idx = from + i })

let script_lang = function
  | "ja" -> "Japanese"
  | "zh" -> "Chinese"
  | "ru" -> "Russian"
  | "ar" -> "Arabic"
  | "he" -> "Hebrew"
  | _    -> "English"

let resolve_lang cfg detected =
  match List.assoc_opt detected cfg.Types.lang_map with
  | Some l -> l
  | None   -> script_lang detected

(* Which file is at a path, as far as stat can tell: device, inode, size,
   mtime, ctime.  Only ever compared whole. *)
type file_id = int * int * int * float * float

let file_id_of path : file_id =
  let st = Unix.stat path in
  (st.st_dev, st.st_ino, st.st_size, st.st_mtime, st.st_ctime)

(* The sources' cache dirs: files there are ours to delete. *)
let cache_dirs sources = List.filter_map (fun (b : Source.t) -> b.cache_dir) sources

(* Internal worker state; created by watch, passed down to execute/worker. *)
type state = {
  store           : Store.t;
  fan_in_mutex    : Eio.Mutex.t;
  queue           : PQueue.t;
  on_dweet        : Types.dweet -> unit;
  on_synthesis    : Types.synthesis -> unit;
  paused          : bool ref;
  log_fn          : Types.log_entry -> unit;
  llm_active_docs : int list ref;
  breaker         : Breaker.t;
  gc              : Gc.t;          (* collects what a finished task left dead *)
  verified        : (string, file_id * doc_hash) Hashtbl.t;
                                   (* path -> the file last hashed there (see [verify_source]) *)
  clock           : float Eio.Time.clock_ty Eio.Resource.t;
}

(* Run [f] on runner [runner]'s slot and report the outcome to the breaker. *)
let use_slot (s : state) ~runner (slot : Types.llm_backend) ~doc_id f =
  s.llm_active_docs := doc_id :: !(s.llm_active_docs);
  Fun.protect
    ~finally:(fun () -> s.llm_active_docs := list_remove_one doc_id !(s.llm_active_docs))
    (fun () ->
      match f slot with
      | v -> Breaker.success s.breaker slot.url; v
      | exception (Llm.Unavailable reason as e) ->
        Breaker.failure s.breaker slot.url reason; raise e
      | exception (Eio.Cancel.Cancelled _ as e) ->
        Breaker.abort s.breaker slot.url ~runner; raise e
      | exception e ->
        (* the server answered; the problem is this request *)
        Breaker.success s.breaker slot.url; raise e)

(* --- Execute one task; enqueues children directly --- *)

(* A doc's text so far, the chunks that can be compiled from it (all of
   them once it is complete, the settled ones while a scan is still being
   read) and whether it is complete.  Read per task, not cached: a read
   costs a few ms (20 ms for the largest, 6.5 MB, text) against an LLM call
   of many seconds, and with the scheduler rotating over hundreds of docs a
   cache would hold every text in memory while rarely being hit. *)
let doc_text_chunks (s : state) ~doc_id hash =
  Option.map (fun (text, complete) ->
      (text, (if complete then Generate.chunk_text else Generate.settled_chunks) text, complete))
    (Store.doc_text_so_far s.store ~doc_id hash)

(* The doc's source file can't be used right now: missing (still being
   downloaded) or holding other content (renamed or changed).  That's the
   watcher's to resolve — it re-fetches the file, points the doc at its new
   location, or marks the doc removed (whose tasks are then cancelled) — so
   the task waits [source_wait] seconds and tries again without spending an
   attempt. *)
exception Source_pending of string

let () = Printexc.register_printer (function
  | Source_pending m -> Some ("waiting for source: " ^ m)
  | _ -> None)

let source_wait = 30.0

(* The task ran, but what it produced is useless (e.g. OCR that found no
   text).  Retrying would give the same, so the task is dead-lettered at once
   and the doc marked failed with this message. *)
exception Unusable_output of string

let () = Printexc.register_printer (function
  | Unusable_output m -> Some ("unusable output: " ^ m)
  | _ -> None)

(* A new synthesis sharing this share of its POIs (or more) with an existing
   one would mostly repeat it: the attempt is discarded. *)
let synthesis_max_overlap = 0.6

(* OCR guard: a page "has text" with at least this many non-whitespace
   characters, and at least this share of a doc's pages must have text.
   Real blank, title and picture pages stay well under half of a book. *)
let ocr_min_page_chars = 20
let ocr_min_text_share = 0.5

let ocr_readable texts =
  let with_text = List.length (List.filter (fun t -> Ocr.nonws t >= ocr_min_page_chars) texts) in
  float with_text >= ocr_min_text_share *. float (List.length texts)

(* Before reading a doc's source, make sure it still holds the doc's content:
   otherwise another version's text would be stored under this hash.
   A book's OCR checks before every page, so a hash is remembered for the
   file it was taken of, by its stat: while the same file is unchanged
   (same inode, size, mtime, ctime) the check is one stat, not a re-hash of
   the whole PDF.  A replaced or edited file has a new stat and is hashed
   again. *)
let verify_source (s : state) (doc : doc) =
  let pending m = raise (Source_pending m) in
  let id = try file_id_of doc.file_path with Unix.Unix_error (e, _, _) ->
    pending (doc.file_path ^ ": " ^ Unix.error_message e) in
  let hash = match Hashtbl.find_opt s.verified doc.file_path with
    | Some (id', h) when id' = id -> h
    | _ ->
      let h = try Watcher.hash_file doc.file_path with Sys_error e -> pending e in
      if Hashtbl.length s.verified > 4096 then Hashtbl.reset s.verified;
      Hashtbl.replace s.verified doc.file_path (id, h);
      h in
  if hash <> doc.hash then
    pending (doc.file_path ^ " no longer holds this doc's content")

let execute ~env ~cfg (s : state) ~slot (task : Task.t) =
  let { store; fan_in_mutex; queue;
        on_dweet; on_synthesis; log_fn; _ } = s in
  let doc    = task.doc in
  let doc_id = task.doc_id in
  let with_llm_slot f = match slot with
    | Some (runner, sl) -> use_slot s ~runner sl ~doc_id f
    | None -> failwith "LLM task dispatched to a local runner" in
  let log    = log ~log_fn in
  match task.kind with

  | Task.Extract ->
    (* only a complete text: a scan partly read goes on with its pages *)
    (match Option.map (fun t -> (t, Generate.chunk_text t)) (Store.get_doc_text store doc.hash) with
    | Some (text, chunks) ->
      let total  = List.length chunks in
      log doc.file_name "extract" (Printf.sprintf "cache hit — %s, %d chunks"
        (fmt_size (String.length text)) total);
      enqueue_many store queue doc doc_id (compile_kinds chunks)
    | None ->
      let enqueue_compile text method_label =
        let chunks = Generate.chunk_text text in
        let total  = List.length chunks in
        log doc.file_name "extract" (Printf.sprintf "%s — %s, %d chunks"
          method_label (fmt_size (String.length text)) total);
        enqueue_many store queue doc doc_id (compile_kinds chunks)
      in
      verify_source s doc;
      if Ocr.looks_like_text doc.file_path then begin
        log doc.file_name "extract" "reading text file...";
        let text = Ocr.read_file_text ~env doc.file_path in
        if Ocr.nonws text >= Ocr.min_nonws then begin
          Store.save_doc_text store doc.hash text "plaintext";
          enqueue_compile text "text file"
        end else
          (* nothing to compile: say so, with what little there is *)
          raise (Unusable_output (Printf.sprintf "too little text (%d characters, %d needed): %s"
                   (Ocr.nonws text) Ocr.min_nonws
                   (Util.clip 200 (String.concat " " (String.split_on_char '\n' (String.trim text))))))
      end else begin
        log doc.file_name "extract" "reading text...";
        let work_dir = Ocr.make_work_dir ~data_dir:cfg.data_dir doc.hash in
        let text = Ocr.extract_text ~env ~pdf_path:doc.file_path ~out_dir:work_dir in
        if Ocr.nonws text >= Ocr.min_nonws then begin
          Store.save_doc_text store doc.hash text "native";
          enqueue_compile text "text PDF"
        end else begin
          log doc.file_name "extract" "scanned PDF — needs vision OCR";
          enqueue store queue doc doc_id Task.Render
        end
      end)

  | Task.Render ->
    (* Only counts the pages: each OcrPage task renders its own page right
       before OCR and deletes the image after, so a book waiting for OCR
       holds no page images, only its PDF. *)
    verify_source s doc;
    let n = Ocr.page_count ~env ~pdf_path:doc.file_path in
    log doc.file_name "render" (Printf.sprintf "%d pages to OCR" n);
    enqueue_many store queue doc doc_id
      (List.init n (fun i -> Task.OcrPage { page_n = i + 1 }))

  | Task.OcrPage { page_n } ->
    let ocr_total () = Store.count_kind_tasks store doc_id Task.Name.ocr_page in
    log doc.file_name "ocr" (Printf.sprintf "page %d/%d" page_n (ocr_total ()));
    (* The page is rendered from the doc's PDF (checked to still hold this
       doc's content: hashing costs far less than the OCR call) before an
       LLM slot is taken, and its image deleted whatever the outcome. *)
    verify_source s doc;
    let page_path = Ocr.render_page ~env ~pdf_path:doc.file_path
        ~out_dir:(Ocr.make_work_dir ~data_dir:cfg.data_dir doc.hash) ~page_n in
    let page_text =
      Fun.protect ~finally:(fun () -> try Sys.remove page_path with Sys_error _ -> ())
        (fun () ->
          with_llm_slot (fun slot ->
            (* A failed page raises (-> retry / dead-letter) instead of being
               saved as "" forever. *)
            match Ocr.ocr_page ~env ~cfg ~backend:slot ~page_n page_path with
            | Error e -> failwith e
            | Ok text -> text))
    in
    ignore (Store.save_page_text store doc_id page_n page_text);
    (* Compiling doesn't wait for the whole doc: a chunk is queued as soon as
       the pages read from page 1 on settle it, so a long scan yields posts
       while it is still being read.  When the last page is in, the text is
       stored and the remaining chunks queued.  Checked on every run, not
       only when this page was new: a retried last page must reach the end
       again. *)
    with_mutex fan_in_mutex (fun () ->
      if not (Store.has_doc_text store doc.hash) then begin
        let pages = Store.leading_pages store doc_id in
        let text  = Store.join_pages pages in
        let next  = Store.next_chunk_idx store doc_id in
        let enqueue_chunks chunks =
          if List.length chunks > next then begin
            log doc.file_name "ocr" (Printf.sprintf "pages 1-%d read: chunks %d-%d queued"
              (List.length pages) (next + 1) (List.length chunks));
            enqueue_many store queue doc doc_id (compile_kinds ~from:next chunks)
          end
        in
        (* Whether the OCR model can read the scans is judged once, on the
           pages read when the first chunk is due.  After that the doc's
           POIs come from these pages, so they are never thrown away. *)
        let readable = next > 0 || ocr_readable pages in
        if List.length pages = ocr_total () then begin
          if not readable then begin
            let reason = Printf.sprintf
              "OCR found text on too few of %d pages; the scans are unreadable \
               to the OCR model — retry OCRs every page again" (List.length pages) in
            Store.reset_ocr_as_failed store doc_id ~error:reason;
            raise (Unusable_output reason)
          end;
          Store.save_doc_text store doc.hash text "vision";
          let chunks = Generate.chunk_text text in
          log doc.file_name "ocr" (Printf.sprintf "complete — %s, %d chunks"
            (fmt_size (String.length text)) (List.length chunks));
          enqueue_chunks chunks
        end
        else if readable then enqueue_chunks (Generate.settled_chunks text)
      end)

  | Task.CompileChunk { chunk_idx } ->
    (match doc_text_chunks s ~doc_id doc.hash with
    | None -> failwith (Printf.sprintf "no text for doc %s" doc.file_name)
    | Some (full_text, chunks, complete) ->
    let label = Printf.sprintf "chunk %d/%d%s" (chunk_idx + 1) (List.length chunks)
        (if complete then "" else " so far") in
    log doc.file_name "compile" label;
    (match List.nth_opt chunks chunk_idx with
    | None ->
      failwith (Printf.sprintf "chunk %d out of range (have %d)" chunk_idx (List.length chunks))
    | Some chunk ->
      with_llm_slot (fun slot ->
        let corrections = Store.get_chunk_corrections store doc_id chunk_idx in
        let lang     = Generate.detect_lang full_text in
        Store.set_doc_lang store doc_id lang;
        let out_lang = resolve_lang cfg lang in
        let pois =
          match Generate.compile_chunk ~env ~cfg ~backend:slot ~corrections ~lang:out_lang chunk with
          | Error e -> failwith e
          | Ok pois -> pois
        in
        log doc.file_name "compile" (Printf.sprintf "%s → %d POIs" label (List.length pois));
        List.iter (fun (p : poi) ->
          match Store.insert_poi_merge store doc_id chunk_idx p with
          | None        -> ()
          | Some poi_id -> enqueue store queue doc doc_id (Task.GenerateDweet { poi_id })
        ) pois)))

  | Task.GenerateDweet { poi_id } ->
    (match Store.get_poi_by_id store poi_id with
    | None ->
      failwith (Printf.sprintf "poi %d not found" poi_id)
    | Some poi ->
      let preview = Util.clip 50 poi.fact in
      log doc.file_name "generate" (Printf.sprintf "poi %d  \"%s\"" poi_id preview);
      with_llm_slot (fun slot ->
        let out_lang = resolve_lang cfg (Store.get_doc_lang store task.doc_id) in
        match Generate.generate_dweet ~env ~cfg ~backend:slot
                ~source_doc:doc.file_name ~lang:out_lang poi with
        | Error e -> failwith e
        | Ok d ->
          let d' = Store.insert_dweet store ~poi_id ~doc_id d in
          on_dweet d'))

  | Task.Synthesize { poi_id } ->
    let companion_ids = Store.find_same_doc_companions store poi_id ~limit:6 in
    let all_ids = poi_id :: companion_ids in
    (* checked before loading any source text: a discard costs one query *)
    match Store.max_synthesis_overlap store all_ids with
    | Some (other, shared)
      when float shared >= synthesis_max_overlap *. float (List.length all_ids) ->
      Store.mark_poi_synthesized store poi_id;
      log doc.file_name "synthesize"
        (Printf.sprintf "poi %d — discarded: shares %d of %d POIs with synthesis %d"
           poi_id shared (List.length all_ids) other)
    | _ ->
    let id_sources = List.filter_map (fun id ->
      match Store.get_poi_chunk store id with
      | None -> None
      | Some (p, chunk, name, src_doc_id) -> Some (id, p, chunk, (name, src_doc_id))
    ) all_ids in
    if List.length id_sources < 2 then
      log doc.file_name "synthesize"
        (Printf.sprintf "poi %d — not enough source POIs (%d), skipping"
           poi_id (List.length id_sources))
    else begin
      let sources     = List.map (fun (_, p, c, (n, _)) -> (p, c, n)) id_sources in
      let source_ids  = List.map (fun (id, _, _, _) -> id) id_sources in
      let unique_docs = List.map (fun (_, _, _, d) -> d) id_sources
                        |> List.sort_uniq compare in
      log doc.file_name "synthesize"
        (Printf.sprintf "poi %d × %d sources / %d docs"
           poi_id (List.length sources) (List.length unique_docs));
      with_llm_slot (fun slot ->
        let out_lang = resolve_lang cfg (Store.get_doc_lang store doc_id) in
        match Generate.generate_synthesis ~env ~cfg ~backend:slot ~lang:out_lang sources with
        | Error reason -> failwith reason
        | Ok s ->
          let s' = Store.insert_synthesis store
            ~source_pois:source_ids
            ~source_doc_ids:(List.map snd unique_docs)
            ~source_docs:(List.map fst unique_docs) s in
          Store.mark_pois_synthesized store source_ids;
          on_synthesis s';
          log doc.file_name "synthesize"
            (Printf.sprintf "saved synthesis %d" s'.Types.id))
    end

(* --- Worker fiber: pop -> execute -> mark done -> check completion --- *)

(* Returns false when there is no text to re-pass over. *)
let enqueue_repass (s : state) doc doc_id =
  match doc_text_chunks s ~doc_id doc.Types.hash with
  | None -> false
  | Some (_, chunks, _) ->
    let total = List.length chunks in
    let pass  = Store.get_pass_count s.store doc_id in
    Store.increment_pass_count s.store doc_id;
    log ~log_fn:s.log_fn doc.Types.file_name "re-pass"
      (Printf.sprintf "pass %d — %d chunks" (pass + 1) total);
    Store.start_pass s.store doc_id;
    enqueue_many s.store s.queue doc doc_id (compile_kinds chunks);
    true

(* When a doc has no pending/running tasks left, decide what happens next:
   - dead-lettered tasks  -> 'failed'; wait for a manual retry
   - pass found no new POIs -> 'done'; the doc has converged
   - otherwise             -> start another pass *)
let check_doc_complete (s : state) (task : Task.t) =
  let doc = task.doc and doc_id = task.doc_id in
  let finish status msg =
    Store.update_doc_status s.store doc_id status;
    log ~log_fn:s.log_fn doc.file_name (Doc_status.to_string status) msg
  in
  with_mutex s.fan_in_mutex (fun () ->
    if Store.get_doc_status s.store doc_id <> Some Doc_status.Removed
    && Store.pending_task_count s.store doc_id = 0 then begin
      PQueue.set_boost s.queue doc_id Boost.Normal;
      Store.set_doc_boost s.store doc_id Boost.Normal;
      let failed = Store.failed_task_count s.store doc_id in
      if failed > 0 then
        finish Doc_status.Failed (Printf.sprintf "%d dead-lettered tasks; retry to resume" failed)
      else
        let fresh = Store.new_pois_this_pass s.store doc_id in
        if fresh = 0 then
          finish Doc_status.Done "pass produced no new POIs — converged"
        else if not (enqueue_repass s doc doc_id) then
          finish Doc_status.Done "no text to re-pass"
    end)

(* Backoff after failure n (1-based): 30s, 5 min, 30 min.  Long enough to
   ride out transient trouble (a model loading, a briefly overloaded server),
   short enough that a task that always fails is dead-lettered within ~35 min
   instead of blocking its doc. *)
let retry_delays = [| 30.0; 300.0; 1800.0 |]

let retry_delay attempts =
  retry_delays.(max 0 (min (attempts - 1) (Array.length retry_delays - 1)))

let handle_task_failure ~sw ~clock (s : state) (task : Task.t) msg =
  let tag = Task.kind_name task.kind in
  match Store.record_task_failure s.store task.id msg with
  | `Retry attempts ->
    let delay = retry_delay attempts in
    log ~log_fn:s.log_fn task.doc.file_name tag
      (Printf.sprintf "ERROR (attempt %d/%d, retry in %.0fs): %s"
         attempts Store.max_task_attempts delay msg);
    (* Task is already 'pending' in the DB, so a restart during the backoff
       still resumes it; the fiber just delays re-queuing in memory. *)
    Eio.Fiber.fork ~sw (fun () ->
      Eio.Time.sleep clock delay;
      PQueue.push s.queue task.doc_id task)
  | `Dead ->
    log ~log_fn:s.log_fn task.doc.file_name tag
      (Printf.sprintf "DEAD after %d attempts: %s" Store.max_task_attempts msg);
    (* A dead task must not block the rest of the doc *)
    check_doc_complete s task

(* Run one popped task to completion and record the outcome. *)
(* Garbage collection happens here, once a task has ended: whatever it (or
   its doc) held may have just died — not inside the task, which, still
   running, is itself a root keeping everything it reads alive. *)
let collect_after (s : state) (task : Task.t) =
  try Gc.collect s.gc ~doc_id:task.doc_id task.doc.hash with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn -> log ~log_fn:s.log_fn task.doc.file_name "gc" ("ERROR: " ^ Printexc.to_string exn)

let run_task ~env ~sw ~cfg (s : state) ~slot (task : Task.t) =
  (* The doc's name/path can change while a task waits (rename in the
     source); always run against the current row, not the queued copy. *)
  let task = match Store.get_doc_by_id s.store task.doc_id with
    | Some doc -> { task with doc }
    | None     -> task
  in
  (* Tasks of a removed doc can still surface: children enqueued by a task
     that was running at removal, or a retry waiting out its backoff. *)
  if Store.get_doc_status s.store task.doc_id = Some Doc_status.Removed then begin
    Store.mark_task_cancelled s.store task.id;
    collect_after s task
  end else
  match
    Store.mark_task_running s.store task.id;
    execute ~env ~cfg s ~slot task
  with
  | () ->
    Store.mark_task_done s.store task.id;
    (try check_doc_complete s task
     with exn ->
       log ~log_fn:s.log_fn task.doc.file_name "re-pass"
         (Printf.sprintf "ERROR: %s" (Printexc.to_string exn)));
    collect_after s task
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception Llm.Unavailable _ ->
    (* The backend is down, not the task: requeue without charging an
       attempt.  The breaker holds this backend's runners back meanwhile. *)
    Store.mark_task_pending s.store task.id;
    PQueue.push s.queue task.doc_id task
  | exception Unusable_output reason ->
    (* a no-op when the result's owner already recorded the failure (the OCR
       guard replaces its doc's page tasks with one failed Render task) *)
    Store.mark_task_dead s.store task.id reason;
    log ~log_fn:s.log_fn task.doc.file_name (Task.kind_name task.kind) ("FAILED: " ^ reason);
    check_doc_complete s task;
    collect_after s task
  | exception Source_pending reason ->
    (* Not the task's fault either: wait for the watcher, attempt-free.  The
       source is the doc's, so the whole doc waits: parked, its tasks are
       tried again together after [source_wait], with one log line. *)
    Store.mark_task_pending s.store task.id;
    if PQueue.park s.queue task.doc_id [task] then begin
      log ~log_fn:s.log_fn task.doc.file_name (Task.kind_name task.kind)
        (Printf.sprintf "waiting for source, retry in %.0fs: %s" source_wait reason);
      Eio.Fiber.fork ~sw (fun () ->
        Eio.Time.sleep s.clock source_wait;
        PQueue.unpark s.queue task.doc_id)
    end
  | exception exn ->
    (try handle_task_failure ~sw ~clock:s.clock s task (Printexc.to_string exn)
     with exn2 ->
       Printf.eprintf "  failure handling error for task %d: %s\n%!"
         task.id (Printexc.to_string exn2))

(* [run_task], for the runners: a store write that fails while recording
   the outcome (the DB locked past its timeout, a full disk) is logged and
   the runner goes on.  The task stays 'running' in the DB and is resumed
   at the next start. *)
let run_task_guarded ~env ~sw ~cfg (s : state) ~slot (task : Task.t) =
  try run_task ~env ~sw ~cfg s ~slot task with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn ->
    log ~log_fn:s.log_fn task.doc.file_name (Task.kind_name task.kind)
      (Printf.sprintf "ERROR recording the outcome, resumes after a restart: %s"
         (Printexc.to_string exn))

(* --- Runners ---
   Concurrency follows resources, not a worker count: one runner per LLM
   slot, plus [cfg.local_concurrency] runners for work that needs no LLM
   (hashing, pdftotext, mutool).  A runner secures its resource before it takes a
   task, so a task is 'running' only while it really runs, and during an
   LLM outage tasks stay queued (bumps/drops still apply to them). *)

(* A popped task can't run after all (paused, or the backend went down while
   the runner waited for work): give it back. *)
let give_back (s : state) (task : Task.t) = PQueue.push s.queue task.doc_id task

let llm_runner ~env ~sw ~cfg (s : state) ~runner (slot : Types.llm_backend) =
  let url = slot.url in
  let rec loop () =
    if !(s.paused) then Eio.Time.sleep s.clock 0.5
    else begin
      match Breaker.admit s.breaker url ~runner with
      | `Wait d -> Eio.Time.sleep s.clock (Float.min d 1.0)
      | `Go ->
        let task = PQueue.pop s.queue ~accept:(fun t -> Task.needs_llm t.Task.kind) in
        if !(s.paused) || Breaker.blocked s.breaker url ~runner then begin
          give_back s task;
          Breaker.abort s.breaker url ~runner
        end else
          run_task_guarded ~env ~sw ~cfg s ~slot:(Some (runner, slot)) task
    end;
    Eio.Fiber.yield ();
    loop ()
  in
  loop ()

let local_runner ~env ~sw ~cfg (s : state) =
  let rec loop () =
    if !(s.paused) then Eio.Time.sleep s.clock 0.5
    else begin
      let task = PQueue.pop s.queue ~accept:(fun t -> not (Task.needs_llm t.Task.kind)) in
      if !(s.paused) then give_back s task
      else run_task_guarded ~env ~sw ~cfg s ~slot:None task
    end;
    Eio.Fiber.yield ();
    loop ()
  in
  loop ()

(* --- Main entry point --- *)

let watch ~env ~sw ~cfg ~store ~on_dweet ~on_synthesis ~(sources : Source.t list) ~log_fn (ctl : Types.pipeline_control) =
  let fan_in_mutex = Eio.Mutex.create () in
  let breaker =
    Breaker.create
      ~urls:(List.map (fun (b : Types.llm_backend) -> b.url) cfg.llm_backends)
      ~log:(fun url msg -> log ~log_fn "(llm)" "breaker" (url ^ " " ^ msg))
      ~publish:(fun st -> ctl.llm_status := st) in
  Breaker.publish breaker;
  let queue        = PQueue.create ~strategy:ctl.strategy in
  let clock        = Eio.Stdenv.clock env in
  let s = { store; fan_in_mutex; queue;
            on_dweet; on_synthesis; paused = ctl.paused;
            log_fn; llm_active_docs = ctl.llm_active_docs;
            breaker; clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
            verified = Hashtbl.create 64;
            gc = Gc.create ~store ~data_dir:cfg.data_dir ~tmp_dir:(Ocr.tmp_dir ~data_dir:cfg.data_dir)
                   ~cache_dirs:(cache_dirs sources)
                   ~cache_roots:(Source.cache_roots ~data_dir:cfg.data_dir) } in

  Eio.Fiber.yield ();  (* let server start accepting before we do heavy startup work *)
  Store.reset_running_tasks store;
  (match Store.repair_lost_ocr_pages store with
   | 0 -> ()
   | n -> log ~log_fn "(startup)" "repair"
            (Printf.sprintf "%d OCR pages marked done had lost their text: read again" n));

  let resumed = Store.load_pending_tasks store in
  let resume_counts = Hashtbl.create 64 in
  List.iter (fun (t : Task.t) ->
    let n = Option.value ~default:0 (Hashtbl.find_opt resume_counts t.doc.file_name) in
    Hashtbl.replace resume_counts t.doc.file_name (n + 1)) resumed;
  PQueue.bulk_load queue (List.map (fun (t : Task.t) -> (t.doc_id, t)) resumed);
  Eio.Fiber.yield ();  (* let server breathe after O(N) bulk load *)
  Hashtbl.iter (fun name count ->
    log ~log_fn name "resume" (Printf.sprintf "%d tasks" count)
  ) resume_counts;
  Store.get_all_boosts store |> List.iter (fun (doc_id, b) -> PQueue.set_boost queue doc_id b);

  (* Sources -> docs.  What the watcher decides about a doc, done to the
     queue and the files here. *)
  let watcher = Watcher.create ~store ~sources ~status:ctl.source_status ~hooks:{
      log     = log ~log_fn;
      queue   = (fun doc doc_id -> enqueue store queue doc doc_id Task.Extract);
      requeue = (fun doc_id tasks -> PQueue.push_many queue doc_id tasks);
      drop    = (fun doc_id hash ~also ->
                   PQueue.remove_doc queue doc_id;
                   Gc.collect ~also s.gc ~doc_id hash);
    } in

  (* Per item, so one failure is logged and the loop goes on. *)
  let guarded label f =
    match f () with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn -> log ~log_fn label "error" (Printexc.to_string exn)
  in

  (* Periodic sweep (see Gc): whatever collection right after tasks missed.
     The first runs at startup, for what a crash or hard stop left behind.
     One log line per run that freed anything. *)
  let gc_interval = 60.0 and gc_grace = 120.0 in
  let gc_total = ref 0 in   (* bytes freed since start *)
  let sweep () =
    let swept = Gc.sweep s.gc ~grace:gc_grace in
    let c = Gc.take_collected s.gc in
    gc_total := !gc_total + c.bytes + swept.bytes + swept.db_bytes;
    let part label (g : Gc.stats) =
      if g.files + g.pages = 0 then None
      else Some (Printf.sprintf "%s %d files/dirs (%s), %d page texts"
                   label g.files (fmt_size g.bytes) g.pages) in
    let parts = List.filter_map Fun.id [
      part (Printf.sprintf "after %d tasks:" c.tasks) c;
      part "sweep:" swept;
      (if swept.evicted = 0 then None
       else Some (Printf.sprintf "%d removed docs deleted" swept.evicted));
      (if swept.purged = 0 then None
       else Some (Printf.sprintf "%d deleted workspaces purged" swept.purged));
      (if swept.forgotten = 0 then None
       else Some (Printf.sprintf "%d audit entries past a year forgotten" swept.forgotten));
      (if swept.db_bytes = 0 then None
       else Some ("database file " ^ fmt_size swept.db_bytes ^ " smaller"));
    ] in
    if parts <> [] then
      log ~log_fn "(gc)" "run"
        (Printf.sprintf "freed %s; %s; %s since start"
           (fmt_size (c.bytes + swept.bytes + swept.db_bytes))
           (String.concat "; " parts) (fmt_size !gc_total))
  in
  let gc_loop () =
    let rec loop () =
      guarded "(gc)" sweep;
      Eio.Time.sleep clock gc_interval;
      loop ()
    in
    loop ()
  in

  (* A source added from the admin UI (a feed).  It is listed once first, so
     a link that isn't a feed is refused now rather than failing at every
     poll; then watched, and stored to be watched again after a restart. *)
  let add_source ~workspace spec =
    let ( let* ) = Result.bind in
    let* src = Source.of_spec ~env ~data_dir:cfg.data_dir spec in
    let src = { src with workspace } in
    let* () =
      if List.exists (fun (b : Source.t) -> b.workspace = workspace && b.name = src.name)
           (Watcher.sources watcher)
      then Error "already watched" else Ok () in
    let* () = match src.list_docs () with
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception exn ->
        Error ("couldn't read it: " ^ Util.error_message exn)
      | [] -> Error "nothing found there: is it an RSS or Atom feed?"
      | _ -> Ok () in
    let* () = Watcher.add_source watcher src in
    Store.add_source store ~workspace ~name:src.name ~spec;
    Gc.set_cache_dirs s.gc (cache_dirs (Watcher.sources watcher));
    Ok src.name
  in

  (* Admin actions, handled as they arrive — independent of the scan tick and
     of pause (pausing stops the runners, not bookkeeping). *)
  let handle_command (cmd : Types.command) =
    match cmd with
    | Types.Set_boost (id, b) -> PQueue.set_boost queue id b   (* the server stored it *)
    | Types.Retry_failed doc_id ->
      let tasks = Store.requeue_failed store ~doc_id in
      List.iter (fun (t : Task.t) -> PQueue.push queue t.doc_id t) tasks;
      if tasks <> [] then
        log ~log_fn "(dead-letter)" "retry"
          (Printf.sprintf "requeued %d failed tasks" (List.length tasks))
    | Types.Add_source { workspace; spec; reply } ->
      (* its first listing is a network fetch: don't hold up other commands *)
      Eio.Fiber.fork ~sw (fun () -> Eio.Promise.resolve reply (add_source ~workspace spec))
    | Types.Remove_source { workspace; name; reply } ->
      Eio.Promise.resolve reply (
        if not (List.exists (fun (w, n, _) -> w = workspace && n = name) (Store.added_sources store)) then
          Error "only sources added from the admin UI can be removed there"
        else begin
          ignore (Watcher.remove_source watcher ~workspace name);
          Store.remove_source store ~workspace ~name;
          Gc.set_cache_dirs s.gc (cache_dirs (Watcher.sources watcher));
          Ok ()
        end)
    | Types.Create_workspace { name; reply } ->
      Eio.Promise.resolve reply (
        Result.map (fun workspace ->
          ignore (Watcher.add_source watcher (Source.inbox ~data_dir:cfg.data_dir workspace));
          log ~log_fn "(admin)" "workspace" ("created: " ^ name);
          workspace)
          (Workspace.create store ~name))
    | Types.Delete_workspace { workspace; reply } ->
      Eio.Promise.resolve reply (
        Result.map (fun () ->
          (* its sources stop: their docs are removed as when a source goes *)
          List.iter (fun (b : Source.t) ->
            if b.workspace = workspace then ignore (Watcher.remove_source watcher ~workspace b.name))
            (Watcher.sources watcher);
          (* and docs no source held any more *)
          List.iter (fun (doc_id, w, hash, _) ->
            if w = workspace then begin
              ignore (Store.mark_doc_removed store doc_id);
              PQueue.remove_doc queue doc_id;
              Gc.collect s.gc ~doc_id hash
            end) (Store.live_docs store);
          Gc.set_cache_dirs s.gc (cache_dirs (Watcher.sources watcher));
          log ~log_fn "(admin)" "workspace" "deleted: restorable for 7 days, then purged")
          (Workspace.delete store workspace))
    | Types.Restore_workspace { workspace; reply } ->
      Eio.Promise.resolve reply (
        Result.map (fun () ->
          (* its inbox and added sources again; their docs come back as
             their content is found again *)
          let added = List.filter_map (fun (w, _, spec) ->
            if w <> workspace then None
            else Result.to_option (Source.of_spec ~env ~data_dir:cfg.data_dir spec)
                 |> Option.map (fun (src : Source.t) -> { src with workspace }))
            (Store.added_sources store) in
          List.iter (fun src -> ignore (Watcher.add_source watcher src))
            (Source.inbox ~data_dir:cfg.data_dir workspace :: added);
          Gc.set_cache_dirs s.gc (cache_dirs (Watcher.sources watcher));
          log ~log_fn "(admin)" "workspace" "restored")
          (Workspace.restore store workspace))
    | Types.Recompile_flagged ->
      List.iter (fun (doc_id, (doc : doc)) ->
        Store.set_needs_recompile store doc_id false;
        Store.update_doc_status store doc_id Doc_status.Processing;
        log ~log_fn doc.file_name "flagged" "re-pass with corrections";
        ignore (enqueue_repass s doc doc_id)
      ) (Store.docs_needing_recompile store)
  in

  let commander () =
    (* flags set while we were down *)
    Eio.Stream.add ctl.commands Types.Recompile_flagged;
    let rec loop () =
      let cmd = Eio.Stream.take ctl.commands in
      (match handle_command cmd with
       | () -> ()
       | exception (Eio.Cancel.Cancelled _ as e) -> raise e
       | exception exn ->
         log ~log_fn "(admin)" "command" (Printf.sprintf "ERROR: %s" (Printexc.to_string exn)));
      loop ()
    in
    loop ()
  in

  let synth_loop () =
    let interval = 300.0 in
    let rec loop () =
      Eio.Time.sleep clock interval;
      if not !(ctl.paused) then guarded "(synthesis)" (fun () ->
        let seeds = Store.find_synthesis_seeds store ~limit:5 in
        if seeds <> [] then
          log ~log_fn "(synthesis)" "synth-loop"
            (Printf.sprintf "enqueuing %d seeds" (List.length seeds));
        List.iter (fun (seed_poi_id, seed_doc_id) ->
          match Store.get_doc_by_id store seed_doc_id with
          | None -> ()
          | Some seed_doc ->
            enqueue store queue seed_doc seed_doc_id
              (Task.Synthesize { poi_id = seed_poi_id })
        ) seeds);
      loop ()
    in
    loop ()
  in

  let llm_runners = List.mapi (fun runner slot () -> llm_runner ~env ~sw ~cfg s ~runner slot)
                      (llm_slots cfg) in
  let local = List.init cfg.local_concurrency (fun _ () -> local_runner ~env ~sw ~cfg s) in
  Eio.Fiber.all ((fun () -> Watcher.run watcher ~clock:s.clock ~paused:ctl.paused)
                 :: [commander; synth_loop; gc_loop] @ llm_runners @ local)
