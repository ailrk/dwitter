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

  (* For Focused: first doc in order with an accepted task; it keeps its place *)
  let take_front_locked ~accept q =
    match List.find_opt (fun (_, ts) -> has ~accept ts) q.by_doc with
    | None -> None
    | Some (doc_id, tasks) ->
      Option.map (fun (item, remaining) -> set_tasks_locked q doc_id remaining; item)
        (best_first ~accept tasks)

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

    | Types.Focused ->
      (* by tier; within Up, the doc nearest to done first; otherwise the
         doc with the most work first *)
      (* tier and task count computed once per doc, not per comparison *)
      q.by_doc <- q.by_doc
        |> List.map (fun ((d, ts) as e) -> (tier q d, List.length ts, e))
        |> List.stable_sort (fun (tia, na, _) (tib, nb, _) ->
             match compare tia tib with
             | 0 when tia = 0 -> compare na nb
             | 0 -> compare nb na
             | c -> c)
        |> List.map (fun (_, _, e) -> e);
      take_front_locked ~accept q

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
        | Task.Synthesize _ | Task.EmbedPoi _ -> true | _ -> false) in
      (match List.find_map (fun (doc_id, tasks) ->
         Option.map (fun r -> (doc_id, r)) (best_first ~accept:is_synth tasks)) q.by_doc with
       | Some (doc_id, (item, remaining)) -> set_tasks_locked q doc_id remaining; Some item
       | None -> spread_pop_locked ~accept q)

  let try_pop ?(accept = fun _ -> true) q =
    with_mutex q.mutex (fun () -> try_pop_locked ~accept q)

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

let fmt_size bytes =
  if      bytes < 1_024         then Printf.sprintf "%d B"    bytes
  else if bytes < 1_024 * 1_024 then Printf.sprintf "%.1f KB" (float bytes /. 1_024.)
  else if bytes < 1_024 * 1_024 * 1_024 then Printf.sprintf "%.1f MB" (float bytes /. 1_024. /. 1_024.)
  else                               Printf.sprintf "%.2f GB" (float bytes /. 1_024. /. 1_024. /. 1_024.)

(* Decode one UTF-8 sequence starting at s.[i]; return (codepoint, byte_length). *)
let utf8_decode s i =
  let n = String.length s in
  let b0 = Char.code s.[i] in
  if b0 land 0x80 = 0 then (b0, 1)
  else if b0 land 0xE0 = 0xC0 && i + 1 < n then
    let b1 = Char.code s.[i+1] in
    ((b0 land 0x1F) lsl 6 lor (b1 land 0x3F), 2)
  else if b0 land 0xF0 = 0xE0 && i + 2 < n then
    let b1 = Char.code s.[i+1] in
    let b2 = Char.code s.[i+2] in
    ((b0 land 0x0F) lsl 12 lor (b1 land 0x3F) lsl 6 lor (b2 land 0x3F), 3)
  else if b0 land 0xF8 = 0xF0 && i + 3 < n then
    let b1 = Char.code s.[i+1] in
    let b2 = Char.code s.[i+2] in
    let b3 = Char.code s.[i+3] in
    ((b0 land 0x07) lsl 18 lor (b1 land 0x3F) lsl 12
     lor (b2 land 0x3F) lsl 6 lor (b3 land 0x3F), 4)
  else (b0, 1)

(* Terminal display width of a Unicode codepoint: 2 for CJK/wide, 1 otherwise. *)
let codepoint_width cp =
  if (cp >= 0x1100 && cp <= 0x115F)
  || (cp >= 0x2E80 && cp <= 0x303E)
  || (cp >= 0x3040 && cp <= 0x33FF)
  || (cp >= 0x3400 && cp <= 0x4DBF)
  || (cp >= 0x4E00 && cp <= 0x9FFF)
  || (cp >= 0xA000 && cp <= 0xA4CF)
  || (cp >= 0xAC00 && cp <= 0xD7AF)
  || (cp >= 0xF900 && cp <= 0xFAFF)
  || (cp >= 0xFE10 && cp <= 0xFE6F)
  || (cp >= 0xFF00 && cp <= 0xFF60)
  || (cp >= 0xFFE0 && cp <= 0xFFE6)
  || (cp >= 0x20000 && cp <= 0x2CEAF)
  then 2 else 1

let display_width s =
  let n = String.length s in
  let w = ref 0 in
  let i = ref 0 in
  while !i < n do
    let (cp, bytes) = utf8_decode s !i in
    w := !w + codepoint_width cp;
    i := !i + bytes
  done;
  !w

(* Truncate s so its display width is at most max_w, appending suffix if cut. *)
let truncate_display s max_w suffix =
  if display_width s <= max_w then s
  else begin
    let suf_w  = display_width suffix in
    let target = max_w - suf_w in
    let n      = String.length s in
    let w      = ref 0 in
    let i      = ref 0 in
    let cut    = ref 0 in
    while !i < n && !w < target do
      let (cp, bytes) = utf8_decode s !i in
      let cw = codepoint_width cp in
      if !w + cw > target then i := n  (* stop *)
      else begin w := !w + cw; i := !i + bytes; cut := !i end
    done;
    String.sub s 0 !cut ^ suffix
  end

let short name =
  let s = Filename.remove_extension name in
  truncate_display s 36 "..."

let pad36 s =
  let w = display_width s in
  if w >= 36 then s else s ^ String.make (36 - w) ' '

(* A slot runs requests for one backend (its url, model and options). *)
type llm_slot = Types.llm_backend

(* [cfg] as seen by work running on [slot]: that backend's url, model and
   request options. *)
let slot_cfg (cfg : Types.config) (slot : llm_slot) =
  { cfg with llm_url = slot.url; llm_model = slot.model;
             llm_reasoning_effort = slot.reasoning_effort }

(* One slot per unit of backend concurrency; each slot gets its own runner. *)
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

let enqueue store queue (doc : doc) doc_id kind =
  let id = Store.insert_task store ~doc_id ~kind in
  PQueue.push queue doc_id { Task.id; doc; doc_id; kind }

(* Persist all tasks in one transaction, then make them visible to workers.
   Pushing only after COMMIT means the queue never holds rolled-back ids. *)
let enqueue_many store queue (doc : doc) doc_id kinds =
  let ids = Store.insert_tasks store ~doc_id kinds in
  PQueue.push_many queue doc_id
    (List.map2 (fun id kind -> { Task.id; doc; doc_id; kind }) ids kinds)

let compile_kinds chunks =
  let total = List.length chunks in
  List.mapi (fun i _ -> Task.CompileChunk { chunk_idx = i; total }) chunks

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

(* What garbage collection freed (see [collect_doc] and [sweep]). *)
type gc_stats = {
  mutable docs  : int;   (* docs collected as soon as their text was stored / they were removed *)
  mutable files : int;   (* files and dirs deleted *)
  mutable bytes : int;
  mutable pages : int;   (* OCR page texts deleted from the DB *)
}

let gc_zero () = { docs = 0; files = 0; bytes = 0; pages = 0 }

(* A copy of [g], which is reset to zero. *)
let gc_take g =
  let c = { g with docs = g.docs } in
  g.docs <- 0; g.files <- 0; g.bytes <- 0; g.pages <- 0;
  c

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
  cache_dirs      : string list;   (* sources' cache dirs: their files are ours to delete *)
  collected       : gc_stats;      (* freed by [collect_doc] since the last sweep's report *)
  clock           : float Eio.Time.clock_ty Eio.Resource.t;
}

(* Run [f] on runner [runner]'s slot and report the outcome to the breaker. *)
let use_slot (s : state) ~runner (slot : llm_slot) ~doc_id f =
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

(* A doc's stored text and its chunks.  Read per task, not cached: a read
   costs a few ms (20 ms for the largest, 6.5 MB, text) against an LLM call
   of many seconds, and with the scheduler rotating over hundreds of docs a
   cache would hold every text in memory while rarely being hit. *)
let doc_text_chunks (s : state) hash =
  Option.map (fun text -> (text, Generate.chunk_text text)) (Store.get_doc_text s.store hash)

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

(* OCR guard: a page "has text" with at least this many non-whitespace
   characters, and at least this share of a doc's pages must have text.
   Real blank, title and picture pages stay well under half of a book. *)
(* A new synthesis sharing this share of its POIs (or more) with an existing
   one would mostly repeat it: the attempt is discarded. *)
let synthesis_max_overlap = 0.6

let ocr_min_page_chars = 20
let ocr_min_text_share = 0.5

(* Before reading a doc's source, make sure it still holds the doc's content:
   otherwise another version's text would be stored under this hash. *)
let verify_source (doc : doc) =
  match hash_file doc.file_path with
  | h when h = doc.hash -> ()
  | _ -> raise (Source_pending (doc.file_path ^ " no longer holds this doc's content"))
  | exception Sys_error e -> raise (Source_pending e)

(* --- Garbage: files nothing will read again ---
   A doc's OCR work dir (page images), its OCR page texts and the local
   copies its sources downloaded are only read until its text is stored.
   [collect_doc] deletes them as soon as that happens, or when the doc is
   removed; [sweep] (in [watch]) catches the rest.  Only files under
   _cache/tmp and the sources' own cache dirs are ever deleted — never a
   file a dir: source watches. *)

let in_cache_dirs (s : state) path =
  List.exists (fun d -> String.starts_with ~prefix:(d ^ "/") path) s.cache_dirs

(* [also]: copies no longer listed in source_entries (an entry that just
   disappeared from its source). *)
let collect_doc ?(also = []) (s : state) ~doc_id (DocHash h as hash) =
  let c = s.collected in
  let drop p =
    if Sys.file_exists p then begin
      c.bytes <- c.bytes + Util.remove_tree p;
      c.files <- c.files + 1
    end in
  drop (Filename.concat "_cache/tmp" h);
  c.pages <- c.pages + Store.delete_doc_pages s.store doc_id;
  List.iter (fun p -> if in_cache_dirs s p then drop p)
    (also @ Store.entry_paths s.store hash);
  c.docs <- c.docs + 1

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
    (match doc_text_chunks s doc.hash with
    | Some (text, chunks) ->
      let total  = List.length chunks in
      log doc.file_name "extract" (Printf.sprintf "cache hit — %s, %d chunks"
        (fmt_size (String.length text)) total);
      collect_doc s ~doc_id doc.hash;
      enqueue_many store queue doc doc_id (compile_kinds chunks)
    | None ->
      let enqueue_compile text method_label =
        let chunks = Generate.chunk_text text in
        let total  = List.length chunks in
        log doc.file_name "extract" (Printf.sprintf "%s — %s, %d chunks"
          method_label (fmt_size (String.length text)) total);
        enqueue_many store queue doc doc_id (compile_kinds chunks)
      in
      verify_source doc;
      if Ocr.looks_like_text doc.file_path then begin
        log doc.file_name "extract" "reading text file...";
        let text = Ocr.read_file_text ~env doc.file_path in
        if Ocr.nonws text >= Ocr.min_nonws then begin
          Store.save_doc_text store doc.hash text "plaintext";
          collect_doc s ~doc_id doc.hash;
          enqueue_compile text "text file"
        end else begin
          log doc.file_name "extract" "text file too short, skipping";
          collect_doc s ~doc_id doc.hash     (* nothing will read it again *)
        end
      end else begin
        log doc.file_name "extract" "reading text...";
        let work_dir = Ocr.make_work_dir ~env doc.hash in
        let text = Ocr.extract_text ~env ~pdf_path:doc.file_path ~out_dir:work_dir in
        if Ocr.nonws text >= Ocr.min_nonws then begin
          Store.save_doc_text store doc.hash text "native";
          collect_doc s ~doc_id doc.hash;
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
    verify_source doc;
    let n = Ocr.page_count ~env ~pdf_path:doc.file_path in
    log doc.file_name "render" (Printf.sprintf "%d pages to OCR" n);
    enqueue_many store queue doc doc_id
      (List.init n (fun i -> Task.OcrPage { page_n = i + 1 }))

  | Task.OcrPage { page_n } ->
    let total = Store.count_ocr_tasks store doc_id in
    log doc.file_name "ocr" (Printf.sprintf "page %d/%d" page_n total);
    (* The page is rendered from the doc's PDF (checked to still hold this
       doc's content: hashing costs far less than the OCR call) before an
       LLM slot is taken, and its image deleted whatever the outcome. *)
    verify_source doc;
    let page_path = Ocr.render_page ~env ~pdf_path:doc.file_path
        ~out_dir:(Ocr.make_work_dir ~env doc.hash) ~page_n in
    let page_text =
      Fun.protect ~finally:(fun () -> try Sys.remove page_path with Sys_error _ -> ())
        (fun () ->
          with_llm_slot (fun slot ->
            let cfg = slot_cfg cfg slot in
            (* A failed page raises (-> retry / dead-letter) instead of being
               saved as "" forever. *)
            match Ocr.ocr_page ~env ~cfg ~page_n page_path with
            | Error e -> failwith e
            | Ok p    -> p.content))
    in
      ignore (Store.save_page_text store doc_id page_n page_text);
      (* Checked on every run, not only when this page was new: a retried
         last page must reach the guard below again. *)
      with_mutex fan_in_mutex (fun () ->
          let saved     = Store.count_saved_pages store doc_id in
          let ocr_total = Store.count_ocr_tasks  store doc_id in
          if saved = ocr_total
          && not (Store.task_kind_exists store doc_id Task.Name.compile_chunk) then begin
            let page_texts = Store.get_page_texts store doc_id in
            let with_text = List.length (List.filter (fun (_, t) ->
                Ocr.nonws t >= ocr_min_page_chars) page_texts) in
            let n = List.length page_texts in
            if float with_text < ocr_min_text_share *. float n then begin
              let reason = Printf.sprintf
                "OCR found text on only %d of %d pages; the scans are unreadable \
                 to the OCR model — retry OCRs every page again" with_text n in
              Ocr.rm_rf ~env (Ocr.make_work_dir ~env doc.hash);
              Store.reset_ocr_as_failed store doc_id ~error:reason;
              raise (Unusable_output reason)
            end;
            let full_text =
              page_texts
              |> List.sort (fun (a, _) (b, _) -> compare a b)
              |> List.map snd
              |> String.concat "\n\n"
            in
            Store.save_doc_text store doc.hash full_text "vision";
            collect_doc s ~doc_id doc.hash;
            let chunks  = Generate.chunk_text full_text in
            let total_c = List.length chunks in
            log doc.file_name "ocr" (Printf.sprintf "complete — %s, %d chunks"
              (fmt_size (String.length full_text)) total_c);
            enqueue_many store queue doc doc_id (compile_kinds chunks)
          end)

  | Task.CompileChunk { chunk_idx; total } ->
    log doc.file_name "compile" (Printf.sprintf "chunk %d/%d" (chunk_idx + 1) total);
    (match doc_text_chunks s doc.hash with
    | None ->
      failwith (Printf.sprintf "no text for doc %s" doc.file_name)
    | Some (full_text, chunks) ->
      (match List.nth_opt chunks chunk_idx with
      | None ->
        failwith (Printf.sprintf "chunk %d out of range (have %d)" chunk_idx (List.length chunks))
      | Some chunk ->
        with_llm_slot (fun slot ->
          let cfg = slot_cfg cfg slot in
          let corrections = Store.get_chunk_corrections store doc.hash chunk_idx in
          let lang     = Generate.detect_lang full_text in
          Store.set_doc_lang store doc_id lang;
          let out_lang = resolve_lang cfg lang in
          let pois =
            match Generate.compile_chunk ~env ~cfg ~corrections ~lang:out_lang chunk with
            | Error e -> failwith e
            | Ok pois -> pois
          in
          log doc.file_name "compile" (Printf.sprintf "chunk %d/%d → %d POIs"
            (chunk_idx + 1) total (List.length pois));
          List.iter (fun (p : poi) ->
            match Store.insert_poi_merge store doc.hash chunk_idx p with
            | None        -> ()
            | Some poi_id ->
              enqueue store queue doc doc_id (Task.GenerateDweet { poi_id });
              if store.has_vec then
                enqueue store queue doc doc_id (Task.EmbedPoi { poi_id })
          ) pois)))

  | Task.GenerateDweet { poi_id } ->
    (match Store.get_poi_by_id store poi_id with
    | None ->
      failwith (Printf.sprintf "poi %d not found" poi_id)
    | Some poi ->
      let preview = if String.length poi.fact > 50
                    then String.sub poi.fact 0 47 ^ "..."
                    else poi.fact in
      log doc.file_name "generate" (Printf.sprintf "poi %d  \"%s\"" poi_id preview);
      with_llm_slot (fun slot ->
        let cfg = slot_cfg cfg slot in
        let out_lang = resolve_lang cfg (Store.get_doc_lang store task.doc_id) in
        match Generate.generate_dweet ~env ~cfg
                ~source_doc:doc.file_name ~lang:out_lang poi with
        | Error e -> failwith e
        | Ok d ->
          let d' = Store.insert_dweet store ~poi_id ~doc_id d in
          on_dweet d'))

  | Task.EmbedPoi { poi_id } ->
    if not store.has_vec then
      log doc.file_name "embed" "sqlite-vec unavailable, skipping"
    else begin
      match Store.get_poi_by_id store poi_id with
      | None -> failwith (Printf.sprintf "poi %d not found" poi_id)
      | Some poi ->
        log doc.file_name "embed" (Printf.sprintf "poi %d" poi_id);
        with_llm_slot (fun slot ->
          let text = poi.fact ^ " " ^ poi.why in
          match Llm.embed ~env { Llm.base_url = slot.url; api_key = cfg.llm_api_key }
                  ~model:cfg.embed_model text with
          | Error e -> failwith (Printf.sprintf "embed: %s" e)
          | Ok vec  -> Store.upsert_poi_vec store poi_id (Generate.floats_to_json vec))
    end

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
        let cfg = slot_cfg cfg slot in
        let out_lang = resolve_lang cfg (Store.get_doc_lang store doc_id) in
        match Generate.generate_synthesis ~env ~cfg ~lang:out_lang sources with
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
  match doc_text_chunks s doc.Types.hash with
  | None -> false
  | Some (_, chunks) ->
    let total = List.length chunks in
    let pass  = Store.get_pass_count s.store doc.Types.hash in
    Store.increment_pass_count s.store doc.Types.hash;
    log ~log_fn:s.log_fn doc.Types.file_name "re-pass"
      (Printf.sprintf "pass %d — %d chunks" (pass + 1) total);
    Store.start_pass s.store doc.Types.hash;
    enqueue_many s.store s.queue doc doc_id (compile_kinds chunks);
    true

(* When a doc has no pending/running tasks left, decide what happens next:
   - dead-lettered tasks  -> 'failed'; wait for a manual retry
   - pass found no new POIs -> 'done'; the doc has converged
   - otherwise             -> start another pass *)
let check_doc_complete (s : state) (task : Task.t) =
  let doc = task.doc and doc_id = task.doc_id in
  let finish status msg =
    Store.update_doc_status s.store doc.hash status;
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
        let fresh = Store.new_pois_this_pass s.store doc.hash in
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
let run_task ~env ~sw ~cfg (s : state) ~slot (task : Task.t) =
  (* The doc's name/path can change while a task waits (rename in the
     source); always run against the current row, not the queued copy. *)
  let task = match Store.get_doc_by_id s.store task.doc_id with
    | Some doc -> { task with doc }
    | None     -> task
  in
  (* Tasks of a removed doc can still surface: children enqueued by a task
     that was running at removal, or a retry waiting out its backoff. *)
  if Store.get_doc_status s.store task.doc_id = Some Doc_status.Removed then
    Store.mark_task_cancelled s.store task.id
  else
  match
    Store.mark_task_running s.store task.id;
    execute ~env ~cfg s ~slot task
  with
  | () ->
    Store.mark_task_done s.store task.id;
    (try check_doc_complete s task
     with exn ->
       log ~log_fn:s.log_fn task.doc.file_name "re-pass"
         (Printf.sprintf "ERROR: %s" (Printexc.to_string exn)))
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
    check_doc_complete s task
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

(* --- Runners ---
   Concurrency follows resources, not a worker count: one runner per LLM
   slot, plus [cfg.local_concurrency] runners for work that needs no LLM
   (hashing, pdftotext, mutool).  A runner secures its resource before it takes a
   task, so a task is 'running' only while it really runs, and during an
   LLM outage tasks stay queued (bumps/drops still apply to them). *)

(* A popped task can't run after all (paused, or the backend went down while
   the runner waited for work): give it back. *)
let give_back (s : state) (task : Task.t) = PQueue.push s.queue task.doc_id task

let llm_runner ~env ~sw ~cfg (s : state) ~runner (slot : llm_slot) =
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
          run_task ~env ~sw ~cfg s ~slot:(Some (runner, slot)) task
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
      else run_task ~env ~sw ~cfg s ~slot:None task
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
            cache_dirs = List.filter_map (fun (b : Source.t) -> b.cache_dir) sources;
            collected = gc_zero () } in

  Eio.Fiber.yield ();  (* let server start accepting before we do heavy startup work *)
  Store.reset_running_tasks store;

  let resume_rows = Store.load_pending_resume_rows store in
  let resume_counts = Hashtbl.create 64 in
  let resume_items = List.filter_map (fun (row : Store.resume_row) ->
    match Task.kind_of_name_payload row.kind_str row.payload with
    | None ->
      Printf.eprintf "  resume: unknown task kind '%s'\n%!" row.kind_str;
      None
    | Some kind ->
      let task : Task.t = { id = row.task_id; doc = row.doc; doc_id = row.doc_id; kind } in
      let n = try Hashtbl.find resume_counts row.doc.file_name with Not_found -> 0 in
      Hashtbl.replace resume_counts row.doc.file_name (n + 1);
      Some (row.doc_id, task)
  ) resume_rows in
  PQueue.bulk_load queue resume_items;
  Eio.Fiber.yield ();  (* let server breathe after O(N) bulk load *)
  Hashtbl.iter (fun name count ->
    log ~log_fn name "resume" (Printf.sprintf "%d tasks" count)
  ) resume_counts;
  Store.get_all_boosts store |> List.iter (fun (doc_id, b) -> PQueue.set_boost queue doc_id b);

  (* --- Watchers ---
     The content hash is a doc's identity; a source entry (file, S3 key,
     article) is just a place currently holding some content.  Every source
     runs its own loop at its own interval; all of them feed one registry of
     holders, so the same content found in two sources is one doc, and
     content moving between sources is a rename, not a delete + add.

     Per entry we remember the fingerprint (size+mtime / ETag) and hash we
     last saw.  For sources that [settle] (folders), a new or changed
     fingerprint is only hashed once it is unchanged across two of its
     source's scans, so a file still being copied is never read half-written.  Every change then reduces to "hash gained a
     holder" / "hash lost a holder". *)
  let module W = struct
    type held = {
      key  : string;          (* source name + entry id: unique across sources *)
      src  : Source.t;
      eid  : string;          (* entry id within its source *)
      name : string;
      fp   : string;
      hash : doc_hash;
      path : string;
    }
  end in
  let key_of (src : Source.t) id = src.name ^ "\000" ^ id in
  let tracked : (string, W.held) Hashtbl.t = Hashtbl.create 64 in
  (* Every change to [tracked] is mirrored in the source_entries table, and
     [tracked] starts from it: after a restart an unchanged entry is neither
     downloaded nor hashed again. *)
  let track (h : W.held) =
    Hashtbl.replace tracked h.key h;
    Store.save_source_entry store ~source:h.src.name
      { se_id = h.eid; se_name = h.name; se_fingerprint = h.fp; se_hash = h.hash; se_path = h.path } in
  let untrack (h : W.held) =
    Hashtbl.remove tracked h.key;
    Store.delete_source_entry store ~source:h.src.name ~entry_id:h.eid in
  Store.delete_source_entries_except store ~sources:(List.map (fun (b : Source.t) -> b.name) sources);
  let pending : (string, string) Hashtbl.t = Hashtbl.create 16 in   (* key -> fingerprint *)
  (* Holders that disappeared, with their age in their source's scans.  A loss
     is only acted on once no new entry is still settling (or after a few
     scans), so a rename — old path gone now, new path hashed a scan later —
     never looks like a removal. *)
  let orphans : (string, W.held * int) Hashtbl.t = Hashtbl.create 16 in
  let orphan_max_age = 3 in
  (* Downloads + hashes in flight per scan of one source. *)
  let fetch_concurrency = 4 in
  let register_mutex = Eio.Mutex.create () in
  let holders hash =
    Hashtbl.fold (fun _ (h : W.held) acc -> if h.hash = hash then h :: acc else acc) tracked [] in

  let revive doc_id name =
    let rows = Store.revive_doc store doc_id in
    List.iter (fun (row : Store.resume_row) ->
      match Task.kind_of_name_payload row.kind_str row.payload with
      | None -> ()
      | Some kind ->
        PQueue.push queue row.doc_id
          { Task.id = row.task_id; doc = row.doc; doc_id = row.doc_id; kind }) rows;
    log ~log_fn name "restored" (Printf.sprintf "source is back, %d tasks requeued" (List.length rows))
  in

  (* [held] now holds its hash: register the doc, follow a rename, queue work. *)
  let gained (held : W.held) =
    let name = held.name in
    let doc  = { file_name = name; file_path = held.path; hash = held.hash } in
    Store.insert_doc store ~source:held.src.name doc;
    match Store.get_doc_id store held.hash with
    | None -> ()
    | Some doc_id ->
      (* Identical copies keep the first-seen location; only move the doc
         when its recorded location no longer holds this content. *)
      (match Store.get_doc_by_id store doc_id with
       | Some cur when cur.file_path <> held.path
                    && not (List.exists (fun (h : W.held) -> h.path = cur.file_path)
                              (holders held.hash)) ->
         Store.set_doc_location store held.hash ~source:held.src.name
           ~file_name:name ~file_path:held.path;
         log ~log_fn name "renamed"
           (if cur.file_name <> name then "from " ^ cur.file_name
            else "moved, now in " ^ held.src.name)
       | _ -> ());
      if Store.get_doc_status store doc_id = Some Doc_status.Removed then revive doc_id name;
      if not (Store.any_task_exists store doc_id) then begin
        let size = (try (Unix.stat held.path).st_size with _ -> 0) in
        Store.start_pass store held.hash;
        enqueue store queue doc doc_id Task.Extract;
        Store.update_doc_status store held.hash Doc_status.Processing;
        log ~log_fn name "queued" (Printf.sprintf "%s from %s" (fmt_size size) held.src.name)
      end
  in

  (* No source holds this content any more: stop working on it.  Posts, POIs
     and syntheses stay; [revive] undoes this if the content comes back. *)
  let remove_doc ?also doc_id name =
    if Store.get_doc_status store doc_id <> Some Doc_status.Removed then begin
      let n = Store.mark_doc_removed store doc_id in
      PQueue.remove_doc queue doc_id;
      (match Store.get_doc_by_id store doc_id with
       | Some d -> collect_doc ?also s ~doc_id d.hash
       | None -> ());
      log ~log_fn name "removed" (Printf.sprintf "source gone, %d tasks cancelled" n)
    end
  in

  (* [held] no longer holds its hash (removed, or its content changed). *)
  let lost (held : W.held) =
    match Store.get_doc_id store held.hash with
    | None -> ()
    | Some doc_id ->
      match Store.get_doc_by_id store doc_id, holders held.hash with
      | None, _ -> ()
      | Some cur, [] -> remove_doc ~also:[held.path] doc_id cur.file_name
      | Some cur, other :: _ when cur.file_path = held.path ->
        Store.set_doc_location store held.hash ~source:other.src.name
          ~file_name:other.name ~file_path:other.path;
        log ~log_fn other.name "renamed"
          (if cur.file_name <> other.name then "from " ^ cur.file_name
           else Printf.sprintf "moved from %s to %s" held.src.name other.src.name)
      | Some _, _ -> ()
  in

  (* Errors are per entry: one unreadable / vanished file is logged and
     retried on the next scan, never fatal to the watcher. *)
  let guarded label f =
    match f () with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn ->
      log ~log_fn label "watcher"
        (Printf.sprintf "skipped, will retry: %s" (Printexc.to_string exn))
  in

  (* Startup: once every source has listed successfully and new entries have
     settled, a doc whose content nothing holds was removed while we were
     down — if its source mirrors its listing, or is no longer configured.
     Docs of [Keep] sources stay (their entries age out of the listing). *)
  let scans : (string, int) Hashtbl.t = Hashtbl.create 4 in   (* source -> successful scans *)
  let reconciled = ref false in
  let reconcile () =
    let held = Hashtbl.fold (fun _ (h : W.held) acc -> h.hash :: acc) tracked [] in
    let policy name = List.find_map (fun (b : Source.t) ->
      if b.name = name then Some b.on_disappear else None) sources in
    List.iter (fun (doc_id, hash, source) ->
      if not (List.mem hash held) && policy source <> Some Source.Keep then
        guarded "(startup)" (fun () ->
          match Store.get_doc_by_id store doc_id with
          | Some d -> remove_doc doc_id d.file_name
          | None -> ())) (Store.live_docs store);
    reconciled := true
  in
  let maybe_reconcile () =
    let count (b : Source.t) = Option.value ~default:0 (Hashtbl.find_opt scans b.name) in
    if not !reconciled
    && List.for_all (fun b -> count b >= 1) sources
    && (Hashtbl.length pending = 0 || List.for_all (fun b -> count b >= orphan_max_age) sources)
    then reconcile ()
  in

  (* each source's last listing, for the admin UI *)
  ctl.source_status := List.map (fun (src : Source.t) -> {
      Types.src_name = src.name; src_interval = src.poll_interval;
      src_keeps = src.on_disappear = Source.Keep;
      src_entries = 0; src_last_ok = 0.0; src_error = "" }) sources;
  let set_status (src : Source.t) f =
    ctl.source_status := List.map (fun (st : Types.source_status) ->
      if st.src_name = src.name then f st else st) !(ctl.source_status) in

  let scan (src : Source.t) =
    match src.list_docs () with
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn ->
      (* A failed listing says nothing about what was deleted: keep state. *)
      let msg = Printexc.to_string exn in
      set_status src (fun st -> { st with src_error = msg });
      log ~log_fn ("(" ^ src.name ^ ")") "list" (Printf.sprintf "ERROR: %s" msg)
    | entries ->
      set_status src (fun st -> { st with src_entries = List.length entries;
                                          src_last_ok = Unix.gettimeofday ();
                                          src_error = "" });
      let mine (h : W.held) = h.src.name = src.name in
      let listed = Hashtbl.create (List.length entries) in
      List.iter (fun (e : Source.entry) -> Hashtbl.replace listed (key_of src e.id) ()) entries;
      (* entries gone from the listing: lost (Mirror), or simply kept (Keep) *)
      if src.on_disappear = Source.Mirror then begin
        let gone = Hashtbl.fold (fun key h acc ->
          if mine h && not (Hashtbl.mem listed key) then h :: acc else acc) tracked [] in
        List.iter (fun (h : W.held) ->
          untrack h;
          Hashtbl.replace orphans h.key (h, 0)) gone
      end;
      Hashtbl.filter_map_inplace (fun key fp ->
        if String.starts_with ~prefix:(src.name ^ "\000") key && not (Hashtbl.mem listed key)
        then None else Some fp) pending;
      let ready = List.filter_map (fun (e : Source.entry) ->
        let key = key_of src e.id in
        match Hashtbl.find_opt tracked key with
        | Some h when h.fp = e.fingerprint ->
          (* unchanged at the source.  A missing local copy (collected, or
             the cache cleared) is fetched again only while the doc still
             needs it — otherwise a waiting task would never resume, but a
             finished doc must not be re-downloaded. *)
          if Sys.file_exists h.path || not (Store.doc_needs_source store h.hash) then None
          else Some (e, Some h)
        | _ when src.settle && Hashtbl.find_opt pending key <> Some e.fingerprint ->
          Hashtbl.replace pending key e.fingerprint;   (* new/changed: settle first *)
          None
        | prev -> Some (e, prev)) entries in
      (* Settled entries are downloaded and hashed [fetch_concurrency] at a
         time (both run off the event loop).  Each is registered as soon as
         it is ready, one at a time under [register_mutex] — shared by all
         sources — so [gained]'s look at the other holders of a hash never
         interleaves with another registration. *)
      Eio.Fiber.List.iter ~max_fibers:fetch_concurrency (fun ((e : Source.entry), prev) ->
        guarded e.name (fun () ->
          let path = src.fetch_doc e in
          let key  = key_of src e.id in
          let held = { W.key; src; eid = e.id; name = e.name; fp = e.fingerprint;
                       hash = hash_file path; path } in
          with_mutex register_mutex (fun () ->
            track held;
            Hashtbl.remove pending key;
            gained held;
            match prev with
            | Some (old : W.held) when old.hash <> held.hash ->
              Hashtbl.replace orphans ("~" ^ old.key) (old, 0)
            | _ -> ()))
      ) ready;
      with_mutex register_mutex (fun () ->
        let settled = Hashtbl.length pending = 0 in
        let due = Hashtbl.fold (fun k ((h : W.held), age) acc ->
          if mine h && (settled || age + 1 >= orphan_max_age) then (k, h) :: acc else acc)
          orphans [] in
        Hashtbl.filter_map_inplace (fun _ ((h : W.held), age) ->
          Some (h, if mine h then age + 1 else age)) orphans;
        List.iter (fun (k, (h : W.held)) ->
          Hashtbl.remove orphans k;
          guarded h.name (fun () -> lost h)) due;
        Hashtbl.replace scans src.name
          (1 + Option.value ~default:0 (Hashtbl.find_opt scans src.name));
        maybe_reconcile ())
  in

  (* start from what we knew at the last run *)
  List.iter (fun (src : Source.t) ->
    List.iter (fun (e : Store.source_entry) ->
      let key = key_of src e.se_id in
      Hashtbl.replace tracked key
        { W.key; src; eid = e.se_id; name = e.se_name; fp = e.se_fingerprint;
          hash = e.se_hash; path = e.se_path })
      (Store.load_source_entries store ~source:src.name)) sources;

  (* Periodic sweep for garbage the immediate collection missed: crashes,
     removals mid-work, stale versions, interrupted downloads, sources no
     longer configured.  Files younger than [gc_grace] are left alone: one
     may be a download not registered yet. *)
  let gc_interval = 60.0 and gc_grace = 120.0 in
  let gc_total = ref 0 in   (* bytes freed since start *)
  let sweep () =
    let now = Unix.gettimeofday () in
    let old_enough p = match Unix.lstat p with
      | { Unix.st_mtime; _ } -> now -. st_mtime > gc_grace
      | exception Unix.Unix_error _ -> false in
    let ls dir = try Array.to_list (Sys.readdir dir) with Sys_error _ -> [] in
    let swept = gc_zero () in
    let drop p = swept.bytes <- swept.bytes + Util.remove_tree p; swept.files <- swept.files + 1 in
    (* OCR work dirs no extraction / rendering / OCR will use *)
    let busy = Store.work_dir_hashes store in
    List.iter (fun h -> if not (List.mem h busy) then drop (Filename.concat "_cache/tmp" h))
      (ls "_cache/tmp");
    (* cached copies no doc will read *)
    let needed = Hashtbl.create 64 in
    List.iter (fun p -> Hashtbl.replace needed p ()) (Store.needed_entry_paths store);
    List.iter (fun dir ->
      List.iter (fun f ->
        let p = Filename.concat dir f in
        if not (Hashtbl.mem needed p) && old_enough p then drop p) (ls dir)) s.cache_dirs;
    (* caches of sources that are no longer configured *)
    List.iter (fun root ->
      List.iter (fun sub ->
        let p = Filename.concat root sub in
        if not (List.mem p s.cache_dirs) then drop p) (ls root)) Source.cache_roots;
    swept.pages <- Store.prune_doc_pages store;
    (* one line per run that removed anything: what [collect_doc] freed
       since the last run, what this sweep freed, and the running total *)
    let c = gc_take s.collected in
    gc_total := !gc_total + c.bytes + swept.bytes;
    let part label (g : gc_stats) =
      Printf.sprintf "%s %d files/dirs (%s), %d page texts" label g.files (fmt_size g.bytes) g.pages in
    if c.files + c.pages + swept.files + swept.pages > 0 then
      log ~log_fn "(gc)" "run"
        (Printf.sprintf "freed %s; %s; %s; %s since start"
           (fmt_size (c.bytes + swept.bytes))
           (part (Printf.sprintf "%d docs done:" c.docs) c)
           (part "sweep:" swept)
           (fmt_size !gc_total))
  in
  let gc_loop () =
    let rec loop () =
      Eio.Time.sleep clock gc_interval;
      guarded "(gc)" sweep;
      loop ()
    in
    loop ()
  in

  let watchers = List.map (fun (src : Source.t) () ->
    let rec loop () =
      if not !(ctl.paused) then scan src;
      Eio.Time.sleep clock src.poll_interval;
      loop ()
    in
    loop ()) sources in

  (* Admin actions, handled as they arrive — independent of the scan tick and
     of pause (pausing stops the runners, not bookkeeping). *)
  let handle_command (cmd : Types.command) =
    match cmd with
    | Types.Set_boost (id, b) -> PQueue.set_boost queue id b   (* the server stored it *)
    | Types.Retry_failed doc_id ->
      let rows = Store.requeue_failed store ~doc_id in
      List.iter (fun (row : Store.resume_row) ->
        match Task.kind_of_name_payload row.kind_str row.payload with
        | None -> Printf.eprintf "  retry: unknown task kind '%s'\n%!" row.kind_str
        | Some kind ->
          Store.update_doc_status store row.doc.hash Doc_status.Processing;
          PQueue.push queue row.doc_id
            { Task.id = row.task_id; doc = row.doc; doc_id = row.doc_id; kind }
      ) rows;
      if rows <> [] then
        log ~log_fn "(dead-letter)" "retry"
          (Printf.sprintf "requeued %d failed tasks" (List.length rows))
    | Types.Recompile_flagged ->
      List.iter (fun (doc_id, (doc : doc)) ->
        Store.set_needs_recompile store doc.hash false;
        Store.update_doc_status store doc.hash Doc_status.Processing;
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
      if not !(ctl.paused) then begin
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
        ) seeds
      end;
      loop ()
    in
    loop ()
  in

  let llm_runners = List.mapi (fun runner slot () -> llm_runner ~env ~sw ~cfg s ~runner slot)
                      (llm_slots cfg) in
  let local = List.init cfg.local_concurrency (fun _ () -> local_runner ~env ~sw ~cfg s) in
  Eio.Fiber.all (watchers @ [commander; synth_loop; gc_loop] @ llm_runners @ local)
