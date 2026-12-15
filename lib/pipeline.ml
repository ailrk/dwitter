open Types
open Util

(* --- Logging --- *)

let short name =
  let s = Filename.remove_extension name in
  Util.truncate_display s 36 "..."

let pad36 s =
  let w = Util.display_width s in
  if w >= 36 then s else s ^ String.make (36 - w) ' '

(* All LLM slots that runs requests for one backend: one slot per unit of
   backend concurrency. *)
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

let log ~log_fn doc_name kind_tag msg =
  let doc = short doc_name in
  Printf.printf "  %s  %-14s  %s\n%!" (pad36 doc) kind_tag msg;
  log_fn { Types.log_doc = doc; log_tag = kind_tag; log_msg = msg }

(* --- Points --- *)

(* A point found in a chunk: merged into one of the chunk's points that says
   nearly the same (longer fields, tags together), giving None; else saved
   as a new point, giving its id. *)
let save_poi store ~doc_id ~chunk (p : poi) =
  match List.find_opt (fun (_, (other : poi)) -> Generate.similar p.fact other.fact) (Store.chunk_pois store doc_id chunk) with
  | Some (id, existing) -> Store.update_poi store id (Generate.merge_pois existing p); None
  | None -> Some (Store.insert_poi store doc_id chunk p)

(* A point with its chunk's text, its document's name and id. *)
let poi_chunk store poi_id =
  Store.poi_source store poi_id
  |> Option.map (fun (poi, chunk_idx, name, doc_id, text) ->
         let chunk =
           match List.nth_opt (Generate.chunk_spans text) chunk_idx with
           | Some span -> Generate.chunk_of text span
           | None -> text
         in
         (poi, chunk, name, doc_id))

(* --- Utility --- *)

let enqueue store queue (doc : doc) doc_id kind =
  let id = Store.insert_task store ~doc_id ~kind in
  Task_queue.push queue doc_id { Task.id; doc; doc_id; kind }

(* Persist ALL tasks of aone doc in one transaction, then make them visible to
   workers. Pushing only after COMMIT means the queue never holds rolled-back
   ids. *)
let enqueue_many store queue (doc : doc) doc_id kinds =
  let ids = Store.insert_tasks store ~doc_id kinds in
  Task_queue.push_many queue doc_id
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
   mtime, ctime. Only ever compared whole. *)
type file_id = int * int * int * float * float

let file_id_of path : file_id =
  let st = Unix.stat path in
  (st.st_dev, st.st_ino, st.st_size, st.st_mtime, st.st_ctime)

(* The sources' cache dirs: files there are to get gced. *)
let cache_dirs sources = List.filter_map (fun (b : Source.t) -> b.cache_dir) sources

(* Internal worker state; created by watch, passed down to execute/worker. *)
type state = {
  store           : Store.t;
  fan_in_mutex    : Eio.Mutex.t;
  queue           : Task_queue.t;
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
  let url = slot.url in
  let run () =
    match f slot with
    | result ->
        Breaker.success s.breaker url;
        result
    | exception (Llm.Unavailable reason as e) ->
        Breaker.failure s.breaker url reason;
        raise e
    | exception (Eio.Cancel.Cancelled _ as e) ->
        Breaker.abort s.breaker url ~runner;
        raise e
    | exception e ->
        (* the server answered; the problem is this request *)
        Breaker.success s.breaker url;
        raise e
  in
  let done_with () = s.llm_active_docs := list_remove_one doc_id !(s.llm_active_docs) in
  s.llm_active_docs := doc_id :: !(s.llm_active_docs);
  Fun.protect ~finally:done_with run

(* --- Execute one task; enqueues children directly --- *)

(* Get a triple: a doc's text so far; the spans of the chunks that can be
   compiled from it (all of them once it is complete, the settled ones while a
   scan is still being read) and whether it is complete.  Spans, not chunk
   strings: a task wants one chunk ([Generate.chunk_of]) or a count, and
   copying every chunk of a book to get there made each task allocate the
   text twice over.
   Read per task, not cached: a read costs a few ms (largest is around MBs of
   text) against an LLM call of many seconds, and with the scheduler rotating
   over hundreds of docs a cache would hold every text in memory while rarely
   being hit. *)
let doc_text_spans (s : state) ~doc_id hash =
  let with_spans (text, complete) =
    let spans = if complete then Generate.chunk_spans text else Generate.settled_spans text in
    (text, spans, complete)
  in
  Store.doc_text_so_far s.store ~doc_id hash
  |> Option.map with_spans

(* The source file isn't ready yet—it may be missing, still downloading, or
   renamed/modified. The watcher will handle this by re-fetching the file,
   updating its path, or marking the doc as removed (which cancels its tasks).
   Wait [source_wait] seconds and retry without counting this as a failed
   attempt. *)
exception Source_pending of string

let () =
  Printexc.register_printer (function
    | Source_pending m -> Some ("waiting for source: " ^ m)
    | _ -> None)

let source_wait = 30.0

(* The task ran, but what it produced is useless (e.g. OCR that found no
   text).  Retrying would give the same result, so the task is dead-lettered at
   once and the doc marked failed with this message. *)
exception Unusable_output of string

let () =
  Printexc.register_printer (function
    | Unusable_output m -> Some ("unusable output: " ^ m)
    | _ -> None)

(* A new synthesis sharing this share of its POIs (or more) with an existing
   one would mostly repeat it: the attempt is discarded. *)
let synthesis_max_overlap = 0.6

(* OCR guard: a page "has text" with at least this many non-whitespace
   characters, and at least this share of a doc's pages must have text. *)
let ocr_min_page_chars = 20
let ocr_min_text_share = 0.5

let ocr_readable texts =
  let has_text t = Ocr.nonws t >= ocr_min_page_chars in
  let with_text = List.length (List.filter has_text texts) in
  float with_text >= ocr_min_text_share *. float (List.length texts)

(* Before reading a doc's source, make sure it still holds the doc's content.
   Otherwise another version's text would be stored under this hash.
   A book's OCR checks before every page, so a hash is remembered for the
   file it was taken of, by its stat: while the same file is unchanged
   (same inode, size, mtime, ctime) the check is one stat, not a re-hash of
   the whole PDF.  A replaced or edited file has a new stat and is hashed
   again. *)
let verify_source (s : state) (doc : doc) =
  let pending message = raise (Source_pending message) in
  let path = doc.file_path in
  let id =
    try file_id_of path with
    | Unix.Unix_error (e, _, _) -> pending (path ^ ": " ^ Unix.error_message e)
  in
  let hash_again () =
    let hash = try Watcher.hash_file path with Sys_error e -> pending e in
    if Hashtbl.length s.verified > 4096 then Hashtbl.reset s.verified;
    Hashtbl.replace s.verified path (id, hash);
    hash
  in
  let hash =
    match Hashtbl.find_opt s.verified path with
    | Some (same, hash) when same = id -> hash
    | _ -> hash_again ()
  in
  if hash <> doc.hash then pending (path ^ " no longer holds this doc's content")

(* What every task's step needs: the environment, the state, the task's doc,
   and a way to run on its LLM slot. *)
type job = {
  env      : Eio_unix.Stdenv.base;
  cfg      : Types.config;
  s        : state;
  doc      : doc;
  doc_id   : int;
  with_llm : 'a. (Types.llm_backend -> 'a) -> 'a;
  log      : string -> string -> unit;   (* tag, message: about the job's doc *)
}

let fail_with = function
  | Ok v -> v
  | Error e -> failwith e

(* The mode the job's doc is read with: its workspace's.  Points and posts
   are only made in a started workspace. *)
let mode (j : job) =
  match Option.bind (Store.doc_workspace j.s.store j.doc_id) (Mode.of_workspace j.s.store) with
  | Some m -> m
  | None -> failwith "the workspace isn't started: it has no mode yet"

(* A point as the model gave it, its quote checked: found in the chunk it
   came from, it is cited with its page; not found, it is dropped (a
   citation is never invented), the point kept. *)
let cited ~full_text ~chunk_idx (p : poi) =
  let cite =
    match p.cite, List.nth_opt (Generate.chunk_spans full_text) chunk_idx with
    | Some c, Some (start, stop) -> Cite.locate ~text:full_text ~start ~stop c.quote
    | _ -> None
  in
  { p with cite }

(* Compile tasks for a doc's chunks, if its workspace is started; a
   workspace in setup only has its text extracted (starting it compiles
   what is there). *)
let enqueue_compile_kinds (s : state) (doc : doc) doc_id kinds =
  let started =
    Store.doc_workspace s.store doc_id
    |> Option.fold ~none:false ~some:(fun w -> Store.workspace_mode s.store w <> None)
  in
  if started then enqueue_many s.store s.queue doc doc_id kinds
  else if kinds <> [] then log ~log_fn:s.log_fn doc.file_name "setup" "text ready; read once the workspace has a mode"

(* Compile tasks for the text's chunks, logged as found by [how]. *)
let enqueue_compile (j : job) text how =
  let chunks = Generate.chunk_spans text in
  j.log "extract" (Printf.sprintf "%s — %s, %d chunks" how (fmt_size (String.length text)) (List.length chunks));
  enqueue_compile_kinds j.s j.doc j.doc_id (compile_kinds chunks)

(* A text file: its text, if there's enough of it. *)
let extract_text_file (j : job) =
  j.log "extract" "reading text file...";
  let text = Ocr.read_file_text ~env:j.env j.doc.file_path in
  let one_line = String.concat " " (String.split_on_char '\n' (String.trim text)) in
  if Ocr.nonws text >= Ocr.min_nonws then begin
    Store.save_doc_text j.s.store j.doc.hash text "plaintext";
    enqueue_compile j text "text file"
  end
  else
    (* nothing to compile: say so, with what little there is *)
    raise
      (Unusable_output
         (Printf.sprintf "too little text (%d characters, %d needed): %s"
            (Ocr.nonws text) Ocr.min_nonws (Util.clip 200 one_line)))

(* A PDF: its text layer, or, for a scan, OCR. *)
let extract_pdf (j : job) =
  j.log "extract" "reading text...";
  let work_dir = Ocr.make_work_dir ~data_dir:j.cfg.data_dir j.doc.hash in
  let text = Ocr.extract_text ~env:j.env ~pdf_path:j.doc.file_path ~out_dir:work_dir in
  if Ocr.nonws text >= Ocr.min_nonws then begin
    Store.save_doc_text j.s.store j.doc.hash text "native";
    enqueue_compile j text "text PDF"
  end
  else begin
    j.log "extract" "scanned PDF — needs vision OCR";
    enqueue j.s.store j.s.queue j.doc j.doc_id Task.Render
  end

(* only a complete text: a scan partly read goes on with its pages *)
let extract (j : job) =
  match Store.get_doc_text j.s.store j.doc.hash with
  | Some text ->
      enqueue_compile j text "cache hit"
  | None ->
      verify_source j.s j.doc;
      if Ocr.looks_like_text j.doc.file_path then extract_text_file j else extract_pdf j

(* Only counts the pages: each OcrPage task renders its own page right
   before OCR and deletes the image after, so a book waiting for OCR holds
   no page images, only its PDF. *)
let render (j : job) =
  verify_source j.s j.doc;
  let pages = Ocr.page_count ~env:j.env ~pdf_path:j.doc.file_path in
  j.log "render" (Printf.sprintf "%d pages to OCR" pages);
  enqueue_many j.s.store j.s.queue j.doc j.doc_id (List.init pages (fun i -> Task.OcrPage { page_n = i + 1 }))

(* The page is rendered from the doc's PDF (checked to still hold this doc's
   content: hashing costs far less than the OCR call) before an LLM slot is
   taken, and its image deleted whatever the outcome.  A failed page raises
   (-> retry / dead-letter) instead of being saved as "" forever. *)
let read_page (j : job) page_n =
  verify_source j.s j.doc;
  let out_dir = Ocr.make_work_dir ~data_dir:j.cfg.data_dir j.doc.hash in
  let page_path = Ocr.render_page ~env:j.env ~pdf_path:j.doc.file_path ~out_dir ~page_n in
  let ocr backend = fail_with (Ocr.ocr_page ~env:j.env ~cfg:j.cfg ~backend ~page_n page_path) in
  Fun.protect ~finally:(fun () -> try Sys.remove page_path with Sys_error _ -> ()) (fun () -> j.with_llm ocr)

(* After a page is read.  Compiling doesn't wait for the whole doc: a chunk
   is queued as soon as the pages read from page 1 on settle it, so a long
   scan yields posts while it is still being read.  When the last page is
   in, the text is stored and the remaining chunks queued.  Checked on every
   run, not only when this page was new: a retried last page must reach the
   end again. *)
let after_page (j : job) ~ocr_total =
  let store = j.s.store in
  let pages = Store.leading_pages store j.doc_id in
  let text = Store.join_pages pages in
  let next = Store.next_chunk_idx store j.doc_id in
  let read = List.length pages in
  let enqueue_chunks chunks =
    if List.length chunks > next then begin
      j.log "ocr" (Printf.sprintf "pages 1-%d read: chunks %d-%d queued" read (next + 1) (List.length chunks));
      enqueue_compile_kinds j.s j.doc j.doc_id (compile_kinds ~from:next chunks)
    end
  in
  (* Whether the OCR model can read the scans is judged once, on the pages
     read when the first chunk is due.  After that the doc's POIs come from
     these pages, so they are never thrown away. *)
  let readable = next > 0 || ocr_readable pages in
  let unreadable () =
    let reason =
      Printf.sprintf
        "OCR found text on too few of %d pages; the scans are unreadable to the OCR model — retry OCRs every page again"
        read
    in
    Store.reset_ocr_as_failed store j.doc_id ~error:reason;
    raise (Unusable_output reason)
  in
  let complete () =
    let chunks = Generate.chunk_spans text in
    Store.save_doc_text store j.doc.hash text "vision";
    j.log "ocr" (Printf.sprintf "complete — %s, %d chunks" (fmt_size (String.length text)) (List.length chunks));
    enqueue_chunks chunks
  in
  if read = ocr_total then (if readable then complete () else unreadable ())
  else if readable then enqueue_chunks (Generate.settled_spans text)

let ocr_page (j : job) page_n =
  let ocr_total () = Store.count_kind_tasks j.s.store j.doc_id Task.Name.ocr_page in
  j.log "ocr" (Printf.sprintf "page %d/%d" page_n (ocr_total ()));
  let text = read_page j page_n in
  ignore (Store.save_page_text j.s.store j.doc_id page_n text);
  with_mutex j.s.fan_in_mutex (fun () ->
    if not (Store.has_doc_text j.s.store j.doc.hash) then after_page j ~ocr_total:(ocr_total ()))

let compile (j : job) chunk_idx =
  let store = j.s.store in
  let full_text, spans, complete =
    match doc_text_spans j.s ~doc_id:j.doc_id j.doc.hash with
    | Some found -> found
    | None -> failwith (Printf.sprintf "no text for doc %s" j.doc.file_name)
  in
  let label = Printf.sprintf "chunk %d/%d%s" (chunk_idx + 1) (List.length spans) (if complete then "" else " so far") in
  j.log "compile" label;
  let chunk =
    match List.nth_opt spans chunk_idx with
    | Some span -> Generate.chunk_of full_text span
    | None -> failwith (Printf.sprintf "chunk %d out of range (have %d)" chunk_idx (List.length spans))
  in
  let m = mode j in
  let add_poi (p : poi) =
    match save_poi store ~doc_id:j.doc_id ~chunk:chunk_idx p with
    | Some poi_id -> enqueue store j.s.queue j.doc j.doc_id (Task.GenerateDweet { poi_id })
    | None -> ()
  in
  let run backend =
    let corrections = Store.get_chunk_corrections store j.doc_id chunk_idx in
    let lang = Generate.detect_lang full_text in
    Store.set_doc_lang store j.doc_id lang;
    let lang = resolve_lang j.cfg lang in
    let pois = fail_with (Generate.compile_chunk ~env:j.env ~cfg:j.cfg ~backend ~instructions:m.instructions.compile ~fields:m.fields ~reject:m.reject ~corrections ~lang chunk) in
    j.log "compile" (Printf.sprintf "%s → %d POIs" label (List.length pois));
    List.iter (fun p -> add_poi (cited ~full_text ~chunk_idx p)) pois
  in
  j.with_llm run

let generate (j : job) poi_id =
  let store = j.s.store in
  let poi =
    match Store.get_poi_by_id store poi_id with
    | Some poi -> poi
    | None -> failwith (Printf.sprintf "poi %d not found" poi_id)
  in
  let m = mode j in
  let run backend =
    let lang = resolve_lang j.cfg (Store.get_doc_lang store j.doc_id) in
    let dweet =
      fail_with
        (Generate.generate_dweet ~env:j.env ~cfg:j.cfg ~backend ~instructions:m.instructions.post ~fields:m.fields ~source_doc:j.doc.file_name ~lang poi)
    in
    j.s.on_dweet (Store.insert_dweet store ~poi_id ~doc_id:j.doc_id dweet)
  in
  j.log "generate" (Printf.sprintf "poi %d  \"%s\"" poi_id (Util.clip 50 poi.fact));
  j.with_llm run

(* The most points a synthesis takes besides its seed. *)
let synthesis_companions = 6

(* The points a synthesis of [poi_id] is made from, by where its mode takes
   them from: the seed's neighbours in its own doc, or the points nearest to
   it by meaning in the workspace's other docs (never another workspace's).
   None: the seed has no vector yet. *)
let synthesis_points (j : job) (m : Mode.t) poi_id =
  let store = j.s.store in
  match m.synthesis_from with
  | Mode.This_document -> Some (poi_id :: Store.find_same_doc_companions store poi_id ~limit:synthesis_companions)
  | Mode.Other_documents ->
      let model = j.cfg.embed_model in
      let workspace = Option.get (Store.doc_workspace store j.doc_id) in
      Store.poi_vector store poi_id ~model
      |> Option.map (fun seed ->
             let index = Meaning.index (Store.workspace_vectors store workspace ~model) in
             poi_id :: Meaning.nearest index ~k:synthesis_companions ~keep:(fun _ doc -> doc <> j.doc_id) seed)

(* A synthesis of the points [all_ids] (the seed first) — unless one already
   shares most of them. *)
let synthesize_points (j : job) poi_id all_ids =
  let store = j.s.store in
  let synthesize_from sources =
    let source_ids = List.map (fun (id, _, _, _) -> id) sources in
    let docs = sources |> List.map (fun (_, _, _, doc) -> doc) |> List.sort_uniq compare in
    let m = mode j in
    let run backend =
      let lang = resolve_lang j.cfg (Store.get_doc_lang store j.doc_id) in
      let inputs = List.map (fun (_, poi, chunk, (name, _)) -> (poi, chunk, name)) sources in
      let synthesis =
        fail_with (Generate.generate_synthesis ~env:j.env ~cfg:j.cfg ~backend ~instructions:m.instructions.synthesis ~fields:m.fields ~lang inputs)
      in
      let saved =
        Store.insert_synthesis store ~source_pois:source_ids ~source_doc_ids:(List.map snd docs)
          ~source_docs:(List.map fst docs) synthesis
      in
      Store.mark_pois_synthesized store source_ids;
      j.s.on_synthesis saved;
      j.log "synthesize" (Printf.sprintf "saved synthesis %d" saved.Types.id)
    in
    j.log "synthesize" (Printf.sprintf "poi %d × %d sources / %d docs" poi_id (List.length sources) (List.length docs));
    j.with_llm run
  in
  (* the POIs with their chunks, loaded only when they will be used *)
  let load_sources () =
    all_ids
    |> List.filter_map (fun id ->
           poi_chunk store id
           |> Option.map (fun (poi, chunk, name, doc_id) -> (id, poi, chunk, (name, doc_id))))
  in
  (* checked before loading any source text: a discard costs one query *)
  match Store.max_synthesis_overlap store all_ids with
  | Some (other, shared) when float shared >= synthesis_max_overlap *. float (List.length all_ids) ->
      Store.mark_poi_synthesized store poi_id;
      j.log "synthesize"
        (Printf.sprintf "poi %d — discarded: shares %d of %d POIs with synthesis %d" poi_id shared (List.length all_ids) other)
  | _ ->
      (match load_sources () with
       | sources when List.length sources < 2 ->
           j.log "synthesize" (Printf.sprintf "poi %d — not enough source POIs (%d), skipping" poi_id (List.length sources))
       | sources -> synthesize_from sources)

let synthesize (j : job) poi_id =
  match synthesis_points j (mode j) poi_id with
  | Some all_ids -> synthesize_points j poi_id all_ids
  | None -> j.log "synthesize" (Printf.sprintf "poi %d — no vector yet, skipping" poi_id)

(* Vectors for the doc's points that lack one for the embedding model. *)
let embed_batch = 32

(* Unit vectors for [points], in their order. *)
let embed_points (j : job) points =
  let rec batches = function
    | [] -> []
    | l -> List.filteri (fun n _ -> n < embed_batch) l :: batches (List.filteri (fun n _ -> n >= embed_batch) l)
  in
  batches points
  |> List.concat_map (fun batch ->
         let run (backend : Types.llm_backend) =
           let texts = List.map Meaning.embed_text batch in
           fail_with (Llm.embed ~env:j.env (Llm.endpoint j.cfg backend) ~model:j.cfg.embed_model texts)
         in
         List.map Meaning.unit (j.with_llm run))

let embed (j : job) =
  let model = j.cfg.embed_model in
  let missing = Store.pois_without_vector j.s.store ~doc_id:j.doc_id ~model in
  j.log "embed" (Printf.sprintf "%d points × %s" (List.length missing) model);
  let ids, points = List.split missing in
  Store.set_poi_vectors j.s.store ~model (List.combine ids (embed_points j points))

(* --- The lab: a mode tried, its output kept apart --- *)

(* The trial's mode, or None: the trial is gone (deleted, or its workspace
   started), and its task has nothing left to do. *)
let trial_mode (j : job) trial =
  Store.get_trial j.s.store trial
  |> Option.map (fun (t : Store.trial) ->
         match Mode.of_string t.trial_mode with
         | Ok m -> m
         | Error e -> failwith ("the trial's mode doesn't read: " ^ e))

let trial_compile (j : job) ~trial ~chunk_idx =
  match trial_mode j trial with
  | None -> j.log "trial" (Printf.sprintf "trial %d is gone" trial)
  | Some m ->
      let store = j.s.store in
      let full_text, spans, _ =
        match doc_text_spans j.s ~doc_id:j.doc_id j.doc.hash with
        | Some found -> found
        | None -> failwith (Printf.sprintf "no text for doc %s" j.doc.file_name)
      in
      let chunk =
        match List.nth_opt spans chunk_idx with
        | Some span -> Generate.chunk_of full_text span
        | None -> failwith (Printf.sprintf "chunk %d out of range (have %d)" chunk_idx (List.length spans))
      in
      let add (p : poi) =
        let point_id = Store.insert_trial_point store ~trial ~doc_id:j.doc_id ~chunk_idx p in
        enqueue store j.s.queue j.doc j.doc_id (Task.TrialPost { trial_id = trial; point_id })
      in
      let run backend =
        let lang = resolve_lang j.cfg (Generate.detect_lang full_text) in
        let pois =
          fail_with
            (Generate.compile_chunk ~env:j.env ~cfg:j.cfg ~backend ~instructions:m.instructions.compile ~fields:m.fields
               ~reject:m.reject ~corrections:[] ~lang chunk)
        in
        j.log "trial" (Printf.sprintf "trial %d, chunk %d → %d points" trial (chunk_idx + 1) (List.length pois));
        List.iter (fun p -> add (cited ~full_text ~chunk_idx p)) pois
      in
      j.with_llm run

let trial_post (j : job) ~trial ~point_id =
  match trial_mode j trial, Store.get_trial_point j.s.store point_id with
  | Some m, Some (_, poi) ->
      let run backend =
        let lang = resolve_lang j.cfg (Store.get_doc_lang j.s.store j.doc_id) in
        let post =
          fail_with
            (Generate.generate_dweet ~env:j.env ~cfg:j.cfg ~backend ~instructions:m.instructions.post ~fields:m.fields
               ~source_doc:j.doc.file_name ~lang poi)
        in
        Store.insert_trial_post j.s.store ~trial ~point_id post
      in
      j.with_llm run
  | _ -> j.log "trial" (Printf.sprintf "trial %d is gone" trial)

(* The points a trial writes syntheses from: a few, across its docs (the
   first of each doc, then the second of each...), as (point, its doc). *)
let trial_synthesis_seeds = 4

let trial_seeds points =
  let docs = List.sort_uniq compare (List.map (fun (_, doc, _, _) -> doc) points) in
  let of_doc d = List.filter_map (fun (id, doc, _, _) -> if doc = d then Some (id, doc) else None) points in
  let lists = List.map of_doc docs in
  let rec round lists =
    if List.for_all (( = ) []) lists then []
    else List.filter_map (function x :: _ -> Some x | [] -> None) lists @ round (List.map (function _ :: r -> r | [] -> []) lists)
  in
  List.filteri (fun n _ -> n < trial_synthesis_seeds) (round lists)

let enqueue_trial_syntheses (s : state) trial =
  Store.trial_points s.store trial
  |> trial_seeds
  |> List.iter (fun (point_id, doc_id) ->
         Store.get_doc_by_id s.store doc_id
         |> Option.iter (fun doc -> enqueue s.store s.queue doc doc_id (Task.TrialSynthesize { trial_id = trial; point_id })))

(* The text of a doc's chunk, for a synthesis to quote from. *)
let chunk_of_doc (s : state) ~doc_id chunk_idx =
  Option.bind (Store.get_doc_by_id s.store doc_id) (fun (doc : doc) ->
      Option.bind (doc_text_spans s ~doc_id doc.hash) (fun (text, spans, _) ->
          Option.map (Generate.chunk_of text) (List.nth_opt spans chunk_idx)))
  |> Option.value ~default:""

let trial_synthesize (j : job) ~trial ~point_id =
  let store = j.s.store in
  let points = Store.trial_points store trial in
  match trial_mode j trial, List.find_opt (fun (id, _, _, _) -> id = point_id) points with
  | Some m, Some (_, seed_doc, seed_chunk, _) ->
      let companions =
        match m.synthesis_from with
        | Mode.This_document ->
            points
            |> List.filter (fun (id, doc, _, _) -> doc = seed_doc && id <> point_id)
            |> List.sort (fun (ia, _, ca, _) (ib, _, cb, _) -> compare (abs (ca - seed_chunk), ia) (abs (cb - seed_chunk), ib))
            |> List.filteri (fun n _ -> n < synthesis_companions)
            |> List.map (fun (id, _, _, _) -> id)
        | Mode.Other_documents ->
            (* the trial's few points, embedded now; nothing kept *)
            let vectors = embed_points j (List.map (fun (_, _, _, p) -> p) points) in
            let index = Meaning.index (List.map2 (fun (id, doc, _, _) v -> (id, doc, v)) points vectors) in
            let seed = List.assoc point_id (List.map2 (fun (id, _, _, _) v -> (id, v)) points vectors) in
            Meaning.nearest index ~k:synthesis_companions ~keep:(fun _ doc -> doc <> seed_doc) seed
      in
      let ids = point_id :: companions in
      let source id =
        List.find_opt (fun (i, _, _, _) -> i = id) points
        |> Option.map (fun (_, doc_id, chunk, p) ->
               let name = Option.fold ~none:"" ~some:(fun (d : doc) -> d.file_name) (Store.get_doc_by_id store doc_id) in
               (p, chunk_of_doc j.s ~doc_id chunk, name))
      in
      if companions = [] then j.log "trial" (Printf.sprintf "trial %d, point %d: nothing to write a synthesis with" trial point_id)
      else
        let run backend =
          let lang = resolve_lang j.cfg (Store.get_doc_lang store j.doc_id) in
          let synthesis =
            fail_with
              (Generate.generate_synthesis ~env:j.env ~cfg:j.cfg ~backend ~instructions:m.instructions.synthesis
                 ~fields:m.fields ~lang (List.filter_map source ids))
          in
          Store.insert_trial_synthesis store ~trial ~point_id ~sources:ids synthesis
        in
        j.with_llm run
  | _ -> j.log "trial" (Printf.sprintf "trial %d is gone" trial)

let execute ~env ~cfg (s : state) ~slot (task : Task.t) =
  let with_llm f =
    match slot with
    | Some (runner, backend) -> use_slot s ~runner backend ~doc_id:task.doc_id f
    | None -> failwith "LLM task dispatched to a local runner"
  in
  let job =
    { env
    ; cfg
    ; s
    ; doc      = task.doc
    ; doc_id   = task.doc_id
    ; with_llm
    ; log      = log ~log_fn:s.log_fn task.doc.file_name
    }
  in
  match task.kind with
  | Task.Extract -> extract job
  | Task.Render -> render job
  | Task.OcrPage { page_n } -> ocr_page job page_n
  | Task.CompileChunk { chunk_idx } -> compile job chunk_idx
  | Task.GenerateDweet { poi_id } -> generate job poi_id
  | Task.Synthesize { poi_id } -> synthesize job poi_id
  | Task.Embed -> embed job
  | Task.TrialCompile { trial_id; chunk_idx } -> trial_compile job ~trial:trial_id ~chunk_idx
  | Task.TrialPost { trial_id; point_id } -> trial_post job ~trial:trial_id ~point_id
  | Task.TrialSynthesize { trial_id; point_id } -> trial_synthesize job ~trial:trial_id ~point_id

(* --- Worker fiber: pop -> execute -> mark done -> check completion --- *)

(* Returns false when there is no text to re-pass over. *)
let enqueue_repass (s : state) (doc : doc) doc_id =
  match doc_text_spans s ~doc_id doc.hash with
  | None ->
      false
  | Some (_, chunks, _) ->
      let pass = Store.get_pass_count s.store doc_id + 1 in
      Store.increment_pass_count s.store doc_id;
      log ~log_fn:s.log_fn doc.file_name "re-pass" (Printf.sprintf "pass %d — %d chunks" pass (List.length chunks));
      Store.start_pass s.store doc_id;
      enqueue_compile_kinds s doc doc_id (compile_kinds chunks);
      true

(* When a doc has no pending/running tasks left, decide what happens next:
   - dead-lettered tasks  -> 'failed'; wait for a manual retry
   - pass found no new POIs -> 'done'; the doc has converged
   - otherwise             -> start another pass *)
let doc_complete (s : state) (task : Task.t) =
  let store = s.store in
  let doc_id = task.doc_id in
  let finish status message =
    Store.update_doc_status store doc_id status;
    log ~log_fn:s.log_fn task.doc.file_name (Doc_status.to_string status) message
  in
  let in_setup () =
    Store.doc_workspace store doc_id
    |> Option.fold ~none:false ~some:(fun w -> Store.workspace_mode store w = None)
  in
  let next_step () =
    let failed = Store.failed_task_count store doc_id in
    if failed > 0 then finish Doc_status.Failed (Printf.sprintf "%d dead-lettered tasks; retry to resume" failed)
    else if in_setup () then finish Doc_status.Pending "text ready; waits for the workspace's mode"
    else if Store.new_pois_this_pass store doc_id = 0 then finish Doc_status.Done "pass produced no new POIs — converged"
    else if not (enqueue_repass s task.doc doc_id) then finish Doc_status.Done "no text to re-pass"
  in
  let settled () =
    Store.get_doc_status store doc_id <> Some Doc_status.Removed && Store.pending_task_count store doc_id = 0
  in
  with_mutex s.fan_in_mutex (fun () ->
    if settled () then begin
      Task_queue.set_boost s.queue doc_id Boost.Normal;
      Store.set_doc_boost store doc_id Boost.Normal;
      next_step ()
    end)

(* After a task: its doc's next step, unless it was a trial's (Task.is_trial),
   which makes nothing of the doc's own. *)
let check_doc_complete (s : state) (task : Task.t) =
  match task.kind with
  | Task.TrialCompile { trial_id; _ } ->
      (* a trial's points are all in: its syntheses are written, once *)
      with_mutex s.fan_in_mutex (fun () ->
        if Store.trial_waiting s.store trial_id ~kind:Task.Name.trial_compile = 0
           && not (Store.trial_synthesis_started s.store trial_id)
        then enqueue_trial_syntheses s trial_id)
  | kind when Task.is_trial kind -> ()
  | _ -> doc_complete s task

(* Backoff after failure n (1-based): 30s, 5 min, 30 min. Long enough to ride
   out transient trouble (a model loading, a briefly overloaded server), short
   enough that a task that always fails is dead-lettered within ~35 min instead
   of blocking its doc. *)
let retry_delays = [| 30.0; 300.0; 1800.0 |]

let retry_delay attempts =
  retry_delays.(max 0 (min (attempts - 1) (Array.length retry_delays - 1)))

let handle_task_failure ~sw ~clock (s : state) (task : Task.t) message =
  let log_task = log ~log_fn:s.log_fn task.doc.file_name (Task.kind_name task.kind) in
  match Store.record_task_failure s.store task.id message with
  | `Retry attempts ->
      let delay = retry_delay attempts in
      log_task
        (Printf.sprintf "ERROR (attempt %d/%d, retry in %.0fs): %s" attempts Store.max_task_attempts delay message);
      (* Task is already 'pending' in the DB, so a restart during the backoff
         still resumes it; the fiber just delays re-queuing in memory. *)
      Eio.Fiber.fork ~sw (fun () ->
        Eio.Time.sleep clock delay;
        Task_queue.push s.queue task.doc_id task)
  | `Dead ->
      log_task (Printf.sprintf "DEAD after %d attempts: %s" Store.max_task_attempts message);
      (* A dead task must not block the rest of the doc *)
      check_doc_complete s task

(* Garbage collection happens once a task has ended: whatever it (or its
   doc) held may have just died — not inside the task, which, still running,
   is itself a root keeping everything it reads alive. *)
let collect_after (s : state) (task : Task.t) =
  try Gc.collect s.gc ~doc_id:task.doc_id task.doc.hash with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn -> log ~log_fn:s.log_fn task.doc.file_name "gc" ("ERROR: " ^ Printexc.to_string exn)

(* Run one popped task to completion and record the outcome. *)
let run_task ~env ~sw ~cfg (s : state) ~slot (task : Task.t) =
  let store = s.store in
  (* The doc's name/path can change while a task waits (rename in the
     source); always run against the current row, not the queued copy. *)
  let task =
    match Store.get_doc_by_id store task.doc_id with
    | Some doc -> { task with doc }
    | None -> task
  in
  let log_task = log ~log_fn:s.log_fn task.doc.file_name (Task.kind_name task.kind) in
  let succeeded () =
    Store.mark_task_done store task.id;
    (try check_doc_complete s task with
     | exn -> log ~log_fn:s.log_fn task.doc.file_name "re-pass" (Printf.sprintf "ERROR: %s" (Printexc.to_string exn)));
    collect_after s task
  in
  (* The backend is down, not the task: requeue without charging an
     attempt.  The breaker holds this backend's runners back meanwhile. *)
  let backend_down () =
    Store.mark_task_pending store task.id;
    Task_queue.push s.queue task.doc_id task
  in
  (* a no-op when the result's owner already recorded the failure (the OCR
     guard replaces its doc's page tasks with one failed Render task) *)
  let unusable reason =
    Store.mark_task_dead store task.id reason;
    log_task ("FAILED: " ^ reason);
    check_doc_complete s task;
    collect_after s task
  in
  (* Not the task's fault either: wait for the watcher, attempt-free.  The
     source is the doc's, so the whole doc waits: parked, its tasks are
     tried again together after [source_wait], with one log line. *)
  let waiting_for_source reason =
    Store.mark_task_pending store task.id;
    if Task_queue.park s.queue task.doc_id [ task ] then begin
      log_task (Printf.sprintf "waiting for source, retry in %.0fs: %s" source_wait reason);
      Eio.Fiber.fork ~sw (fun () ->
        Eio.Time.sleep s.clock source_wait;
        Task_queue.unpark s.queue task.doc_id)
    end
  in
  let failed exn =
    try handle_task_failure ~sw ~clock:s.clock s task (Printexc.to_string exn) with
    | again -> Printf.eprintf "  failure handling error for task %d: %s\n%!" task.id (Printexc.to_string again)
  in
  let run () =
    Store.mark_task_running store task.id;
    execute ~env ~cfg s ~slot task
  in
  (* Tasks of a removed doc can still surface: children enqueued by a task
     that was running at removal, or a retry waiting out its backoff. *)
  if Store.get_doc_status store task.doc_id = Some Doc_status.Removed then begin
    Store.mark_task_cancelled store task.id;
    collect_after s task
  end
  else
    match run () with
    | () -> succeeded ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception Llm.Unavailable _ -> backend_down ()
    | exception Unusable_output reason -> unusable reason
    | exception Source_pending reason -> waiting_for_source reason
    | exception exn -> failed exn

(* [run_task], for the runners: a store write that fails while recording
   the outcome (the DB locked past its timeout, a full disk) is logged and
   the runner goes on.  The task stays 'running' in the DB and is resumed
   at the next start. *)
let run_task_guarded ~env ~sw ~cfg (s : state) ~slot (task : Task.t) =
  try run_task ~env ~sw ~cfg s ~slot task with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn ->
      log ~log_fn:s.log_fn task.doc.file_name (Task.kind_name task.kind)
        (Printf.sprintf "ERROR recording the outcome, resumes after a restart: %s" (Printexc.to_string exn))

(* --- Runners ---
   Concurrency follows resources: one runner per LLM slot, plus
   [cfg.local_concurrency] runners for work that needs no LLM (hashing,
   pdftotext, mutool).
   A runner secures its resource before it takes a task, so a task is 'running'
   only while it really runs, and during an LLM outage tasks stay queued
   (bumps/drops still apply to them). *)

(* A popped task can't run after all (paused, or the backend went down while
   the runner waited for work): give it back. *)
let give_back (s : state) (task : Task.t) = Task_queue.push s.queue task.doc_id task

(* While the pipeline is paused only a trial may run: the lab is a person's
   doing, not the pipeline's. *)
let runnable (s : state) (t : Task.t) = Task.is_trial t.kind || not !(s.paused)

(* [step ()] over and over: each takes a task it may run, waiting for one. *)
let run_forever (_ : state) step =
  let rec loop () =
    step ();
    Eio.Fiber.yield ();
    loop ()
  in
  loop ()

(* Paused or resumed: runners waiting for a task look again, as what they
   may take has changed. *)
let pause_watch (s : state) () =
  let rec loop was =
    Eio.Time.sleep s.clock 0.5;
    let now = !(s.paused) in
    if now <> was then Task_queue.wake s.queue;
    loop now
  in
  loop !(s.paused)

let llm_runner ~env ~sw ~cfg (s : state) ~runner (slot : Types.llm_backend) =
  let url = slot.url in
  let take_and_run () =
    let task = Task_queue.pop s.queue ~accept:(fun t -> Task.needs_llm t.Task.kind && runnable s t) in
    if not (runnable s task) || Breaker.blocked s.breaker url ~runner then begin
      give_back s task;
      Breaker.abort s.breaker url ~runner
    end
    else run_task_guarded ~env ~sw ~cfg s ~slot:(Some (runner, slot)) task
  in
  run_forever s (fun () ->
    match Breaker.admit s.breaker url ~runner with
    | `Wait d -> Eio.Time.sleep s.clock (Float.min d 1.0)
    | `Go -> take_and_run ())

let local_runner ~env ~sw ~cfg (s : state) =
  run_forever s (fun () ->
    let task = Task_queue.pop s.queue ~accept:(fun t -> not (Task.needs_llm t.Task.kind) && runnable s t) in
    if not (runnable s task) then give_back s task else run_task_guarded ~env ~sw ~cfg s ~slot:None task)

(* --- Main entry point --- *)

let create_state ~env ~cfg ~store ~on_dweet ~on_synthesis ~(sources : Source.t list) ~log_fn
    (ctl : Types.pipeline_control) =
  let breaker =
    Breaker.create
      ~urls:(List.map (fun (b : Types.llm_backend) -> b.url) cfg.llm_backends)
      ~log:(fun url message -> log ~log_fn "(llm)" "breaker" (url ^ " " ^ message))
      ~publish:(fun states -> ctl.llm_status := states)
  in
  let workspace_of doc_id =
    Store.doc_workspace store doc_id
    |> Option.value ~default:default_workspace
  in
  let settings_of w : Task_queue.settings =
    match Store.get_workspace store w with
    | Some ws -> { weight = ws.ws_weight; paused = ws.ws_paused; strategy = ws.ws_strategy }
    | None -> { weight = 1; paused = false; strategy = Spread }
  in
  let gc =
    Gc.create ~store ~data_dir:cfg.data_dir
      ~tmp_dir:(Ocr.tmp_dir ~data_dir:cfg.data_dir)
      ~cache_dirs:(cache_dirs sources)
      ~cache_roots:(Source.cache_roots ~data_dir:cfg.data_dir)
  in
  Breaker.publish breaker;
  { store
  ; fan_in_mutex    = Eio.Mutex.create ()
  ; queue           = Task_queue.create ~workspace_of ~settings_of
  ; on_dweet
  ; on_synthesis
  ; paused          = ctl.paused
  ; log_fn
  ; llm_active_docs = ctl.llm_active_docs
  ; breaker
  ; gc
  ; verified        = Hashtbl.create 64
  ; clock           = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t)
  }

(* At startup: tasks running when dwitter stopped run again, lost OCR pages
   are read again, and the stored queue (with its bumps) is loaded. *)
let resume (s : state) =
  let store = s.store in
  let log = log ~log_fn:s.log_fn in
  Store.reset_running_tasks store;
  (match Store.repair_lost_ocr_pages store with
   | 0 -> ()
   | n -> log "(startup)" "repair" (Printf.sprintf "%d OCR pages marked done had lost their text: read again" n));
  let resumed = Store.load_pending_tasks store in
  let per_doc = Hashtbl.create 64 in
  let count (t : Task.t) =
    let n = Option.value ~default:0 (Hashtbl.find_opt per_doc t.doc.file_name) in
    Hashtbl.replace per_doc t.doc.file_name (n + 1)
  in
  List.iter count resumed;
  Task_queue.bulk_load s.queue (List.map (fun (t : Task.t) -> (t.doc_id, t)) resumed);
  Eio.Fiber.yield ();   (* let the server breathe after the O(N) load *)
  Hashtbl.iter (fun name n -> log name "resume" (Printf.sprintf "%d tasks" n)) per_doc;
  Store.get_all_boosts store
  |> List.iter (fun (doc_id, boost) -> Task_queue.set_boost s.queue doc_id boost)

(* Per item, one failure is logged and the loop goes on. *)
let guarded (s : state) label f =
  match f () with
  | () -> ()
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn -> log ~log_fn:s.log_fn label "error" (Printexc.to_string exn)

let gc_interval = 60.0
let gc_grace = 120.0

(* What a sweep freed, for its log line; [] when nothing. *)
let freed_parts (collected : Gc.stats) (swept : Gc.stats) =
  let files label (g : Gc.stats) =
    if g.files + g.pages = 0 then []
    else [ Printf.sprintf "%s %d files/dirs (%s), %d page texts" label g.files (fmt_size g.bytes) g.pages ]
  in
  let count n text = if n = 0 then [] else [ Printf.sprintf "%d %s" n text ] in
  List.concat
    [ files (Printf.sprintf "after %d tasks:" collected.tasks) collected
    ; files "sweep:" swept
    ; count swept.evicted "removed docs deleted"
    ; count swept.purged "deleted workspaces purged"
    ; count swept.forgotten "audit entries past a year forgotten"
    ; (if swept.db_bytes = 0 then [] else [ "database file " ^ fmt_size swept.db_bytes ^ " smaller" ])
    ]

(* The periodic sweep (see Gc).  The first runs at startup, to clean up
   after a crash.  Logged only when something is freed. *)
let gc_loop (s : state) () =
  let total = ref 0 in   (* bytes freed since start *)
  let sweep () =
    let swept = Gc.sweep s.gc ~grace:gc_grace in
    let collected = Gc.take_collected s.gc in
    let freed = collected.bytes + swept.bytes + swept.db_bytes in
    total := !total + freed;
    match freed_parts collected swept with
    | [] -> ()
    | parts ->
        log ~log_fn:s.log_fn "(gc)" "run"
          (Printf.sprintf "freed %s; %s; %s since start" (fmt_size freed) (String.concat "; " parts) (fmt_size !total))
  in
  let rec loop () =
    guarded s "(gc)" sweep;
    Eio.Time.sleep s.clock gc_interval;
    loop ()
  in
  loop ()

(* Every [synth_interval] seconds, unless paused, a few POIs ready for a
   synthesis get one queued. *)
let synth_interval = 300.0

let synth_loop ~(cfg : Types.config) (s : state) () =
  let queue kind doc_id =
    Store.get_doc_by_id s.store doc_id |> Option.iter (fun doc -> enqueue s.store s.queue doc doc_id kind)
  in
  (* a workspace that takes its syntheses from other docs needs its points'
     vectors first: its docs get an embed task, then its seeds are those
     with a vector *)
  let seed_workspace (w : Store.workspace) =
    match Mode.of_workspace s.store w.ws_id with
    | None -> ()
    | Some m ->
        let vectors =
          match m.synthesis_from with
          | Mode.This_document -> None
          | Mode.Other_documents ->
              let model = cfg.embed_model in
              let docs = Store.docs_without_vectors s.store w.ws_id ~model in
              if docs <> [] then
                log ~log_fn:s.log_fn "(synthesis)" "synth-loop" (Printf.sprintf "%d docs to embed" (List.length docs));
              List.iter (queue Task.Embed) docs;
              Some model
        in
        let seeds = Store.find_synthesis_seeds s.store w.ws_id ~vectors ~limit:5 in
        if seeds <> [] then
          log ~log_fn:s.log_fn "(synthesis)" "synth-loop" (Printf.sprintf "enqueuing %d seeds" (List.length seeds));
        List.iter (fun (poi_id, doc_id) -> queue (Task.Synthesize { poi_id }) doc_id) seeds
  in
  let seed () = List.iter seed_workspace (Store.live_workspaces s.store) in
  let rec loop () =
    Eio.Time.sleep s.clock synth_interval;
    if not !(s.paused) then guarded s "(synthesis)" seed;
    loop ()
  in
  loop ()

(* --- Admin commands --- *)

(* What the admin commands act on. *)
type admin = {
  a_env     : Eio_unix.Stdenv.base;
  a_cfg     : Types.config;
  a_state   : state;
  a_watcher : Watcher.t;
}

let refresh_cache_dirs (a : admin) = Gc.set_cache_dirs a.a_state.gc (cache_dirs (Watcher.sources a.a_watcher))

let admin_log (a : admin) tag message = log ~log_fn:a.a_state.log_fn "(admin)" tag message

let ( let* ) = Result.bind

(* A source added from the admin UI (a feed).  It is listed once first, so
   a link that isn't a feed is refused now rather than failing at every
   poll; then watched, and stored to be watched again after a restart. *)
let add_source (a : admin) ~workspace spec =
  let already_watched (src : Source.t) =
    Watcher.sources a.a_watcher
    |> List.exists (fun (other : Source.t) -> other.workspace = workspace && other.name = src.name)
  in
  let lists_something (src : Source.t) =
    match src.list_docs () with
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn -> Error ("couldn't read it: " ^ Util.error_message exn)
    | [] -> Error "nothing found there: is it an RSS or Atom feed?"
    | _ -> Ok ()
  in
  let* src = Source.of_spec ~env:a.a_env ~data_dir:a.a_cfg.data_dir spec in
  let src = { src with workspace } in
  let* () = if already_watched src then Error "already watched" else Ok () in
  let* () = lists_something src in
  let* () = Watcher.add_source a.a_watcher src in
  Store.add_source a.a_state.store ~workspace ~name:src.name ~spec;
  refresh_cache_dirs a;
  Ok src.name

(* Only a source added from the admin UI can be removed there. *)
let remove_source (a : admin) ~workspace name =
  let store = a.a_state.store in
  let added = List.exists (fun (w, n, _) -> w = workspace && n = name) (Store.added_sources store) in
  if not added then Error "only sources added from the admin UI can be removed there"
  else begin
    ignore (Watcher.remove_source a.a_watcher ~workspace name);
    Store.remove_source store ~workspace ~name;
    refresh_cache_dirs a;
    Ok ()
  end

(* Workspaces: created with their inbox watched; deleted, their sources stop
   and their docs are removed; restored, their inbox and added sources are
   watched again. *)
let create_workspace (a : admin) name =
  let* workspace = Workspace.create a.a_state.store ~name in
  ignore (Watcher.add_source a.a_watcher (Source.inbox ~data_dir:a.a_cfg.data_dir workspace));
  admin_log a "workspace" ("created: " ^ name);
  Ok workspace

let delete_workspace (a : admin) workspace =
  let s = a.a_state in
  let stop (src : Source.t) =
    if src.workspace = workspace then ignore (Watcher.remove_source a.a_watcher ~workspace src.name)
  in
  let remove (doc_id, w, hash, _) =
    if w = workspace then begin
      ignore (Store.mark_doc_removed s.store doc_id);
      Task_queue.remove_doc s.queue doc_id;
      Gc.collect s.gc ~doc_id hash
    end
  in
  let* () = Workspace.delete s.store workspace in
  (* its sources stop: their docs are removed as when a source goes *)
  List.iter stop (Watcher.sources a.a_watcher);
  (* and docs no source held any more *)
  List.iter remove (Store.live_docs s.store);
  refresh_cache_dirs a;
  admin_log a "workspace" "deleted: restorable for 7 days, then purged";
  Ok ()

let restore_workspace (a : admin) workspace =
  let data_dir = a.a_cfg.data_dir in
  let added_source (w, _name, spec) =
    if w <> workspace then None
    else
      Source.of_spec ~env:a.a_env ~data_dir spec
      |> Result.to_option
      |> Option.map (fun (src : Source.t) -> { src with workspace })
  in
  let* () = Workspace.restore a.a_state.store workspace in
  (* its inbox and added sources again; their docs come back as their
     content is found again *)
  let inbox = Source.inbox ~data_dir workspace in
  let added = List.filter_map added_source (Store.added_sources a.a_state.store) in
  List.iter (fun src -> ignore (Watcher.add_source a.a_watcher src)) (inbox :: added);
  refresh_cache_dirs a;
  admin_log a "workspace" "restored";
  Ok ()

(* Flagged posts: their docs compiled again, with the corrections. *)
let recompile_flagged (a : admin) =
  let s = a.a_state in
  let repass (doc_id, (doc : doc)) =
    Store.set_needs_recompile s.store doc_id false;
    Store.update_doc_status s.store doc_id Doc_status.Processing;
    log ~log_fn:s.log_fn doc.file_name "flagged" "re-pass with corrections";
    ignore (enqueue_repass s doc doc_id)
  in
  List.iter repass (Store.docs_needing_recompile s.store)

(* [workspace] started with the library mode [mode]: fixed on it for good,
   and every doc with text read (one still being extracted is read when its
   text is in).  -> how many were queued. *)
let start_workspace (a : admin) ~workspace mode =
  let s = a.a_state in
  let ( let* ) = Result.bind in
  let* m =
    match mode with
    | `Library id -> Option.to_result ~none:("no mode " ^ id) (Mode.find s.store id)
    | `Draft ->
        let* doc = Option.to_result ~none:"the lab has no draft" (Store.lab_draft s.store workspace) in
        Mode.of_string doc
  in
  let* () = Mode.start s.store workspace m in
  (* the lab is done with: what trials left goes, its test files too *)
  List.iter (fun path -> try Sys.remove path with Sys_error _ -> ()) (Store.clear_lab s.store workspace);
  let read (doc_id, w, _, _) =
    w = workspace
    && (match Store.get_doc_by_id s.store doc_id with
        | Some doc when Option.is_some (doc_text_spans s ~doc_id doc.hash) ->
            Store.update_doc_status s.store doc_id Doc_status.Processing;
            enqueue_repass s doc doc_id
        | _ -> false)
  in
  let queued = List.length (List.filter read (Store.live_docs s.store)) in
  admin_log a "workspace" (Printf.sprintf "started in %s mode: %d documents to read" m.name queued);
  Ok queued

(* The workspace's lab draft tried on [docs]: their first [chunks] chunks
   each (0: all), read as the draft says, posts written for the points
   found; nothing reaches the feed.  Only for a workspace in setup, and docs
   of its own whose text is in.  The last 5 trials are kept.  -> the trial. *)
let max_trial_docs = 10

let start_trial (a : admin) ~workspace ~by ~docs ~chunks =
  let s = a.a_state in
  let ( let* ) = Result.bind in
  let* () = if Store.workspace_mode s.store workspace = None then Ok () else Error "the workspace has started: its mode is fixed" in
  let* doc = Option.to_result ~none:"the lab has no draft yet" (Store.lab_draft s.store workspace) in
  let* _ = Mode.of_string doc in
  let readable = Store.docs_with_text s.store workspace in
  let docs = List.sort_uniq compare docs in
  let* () =
    if docs = [] then Error "choose the documents to try it on"
    else if List.length docs > max_trial_docs then Error (Printf.sprintf "at most %d documents a trial" max_trial_docs)
    else if chunks < 0 then Error "chunks: 0 (all) or more"
    else
      match List.find_opt (fun d -> not (List.exists (fun (id, _, _) -> id = d) readable)) docs with
      | Some d -> Error (Printf.sprintf "document %d isn't this workspace's, or its text isn't in yet" d)
      | None -> Ok ()
  in
  let trial = Store.insert_trial s.store workspace ~by ~mode:doc ~docs ~chunks in
  let queue (id, _, total) =
    if List.mem id docs then
      Store.get_doc_by_id s.store id
      |> Option.iter (fun d ->
             let n = if chunks = 0 then total else min chunks total in
             enqueue_many s.store s.queue d id (List.init n (fun chunk_idx -> Task.TrialCompile { trial_id = trial; chunk_idx })))
  in
  List.iter queue readable;
  Store.delete_trials ~keep:5 s.store workspace;
  admin_log a "lab" (Printf.sprintf "trial %d: %d documents" trial (List.length docs));
  Ok trial

(* A trial's posts or syntheses written again, by the draft as it is now:
   the points stay, so a change to the instructions can be compared on the
   same ones. *)
let rerun_trial (a : admin) ~workspace ~trial ~stage =
  let s = a.a_state in
  let ( let* ) = Result.bind in
  let* () = if Store.workspace_mode s.store workspace = None then Ok () else Error "the workspace has started: its mode is fixed" in
  let* t = Option.to_result ~none:"no such trial" (Store.get_trial s.store trial) in
  let* () = if t.trial_workspace = workspace then Ok () else Error "no such trial" in
  let* doc = Option.to_result ~none:"the lab has no draft yet" (Store.lab_draft s.store workspace) in
  let* _ = Mode.of_string doc in
  Store.reset_trial_stage s.store trial ~mode:doc stage;
  (match stage with
   | `Posts ->
       Store.trial_points s.store trial
       |> List.iter (fun (point_id, doc_id, _, _) ->
              Store.get_doc_by_id s.store doc_id
              |> Option.iter (fun d -> enqueue s.store s.queue d doc_id (Task.TrialPost { trial_id = trial; point_id })))
   | `Syntheses -> enqueue_trial_syntheses s trial);
  admin_log a "lab" (Printf.sprintf "trial %d: %s again" trial (match stage with `Posts -> "posts" | `Syntheses -> "syntheses"));
  Ok ()

(* A new workspace [name] from [from]: in setup (its mode chosen afresh),
   with [from]'s inbox files linked into its own inbox and its other
   sources watched again; their text, already extracted, is shared by
   content.  Members are not carried over: its creator runs it.
   -> it, and the sources that couldn't be added (why). *)
let clone_workspace (a : admin) ~from name =
  let data_dir = a.a_cfg.data_dir in
  let* workspace = create_workspace a name in
  let files = Util.link_tree (Source.inbox_dir ~data_dir from) (Source.inbox_dir ~data_dir workspace) in
  let inbox = Source.inbox_dir ~data_dir from in
  let carried (src : Source.t) =
    let own_inbox = src.spec = "dir:" ^ inbox || src.name = "dir:" ^ inbox in
    if src.workspace <> from || own_inbox then None
    else
      match add_source a ~workspace src.spec with
      | Ok _ -> None
      | Error e -> Some (Printf.sprintf "%s: %s" src.name e)
  in
  let failed = List.filter_map carried (Watcher.sources a.a_watcher) in
  admin_log a "workspace" (Printf.sprintf "%s from workspace %d: %d inbox files" name (let (WorkspaceId n) = from in n) files);
  Ok (workspace, failed)

let retry_failed (a : admin) doc_id =
  let s = a.a_state in
  let tasks = Store.requeue_failed s.store ~doc_id in
  List.iter (fun (t : Task.t) -> Task_queue.push s.queue t.doc_id t) tasks;
  if tasks <> [] then
    log ~log_fn:s.log_fn "(dead-letter)" "retry" (Printf.sprintf "requeued %d failed tasks" (List.length tasks))

(* Admin actions, handled as they arrive: independent of the scan tick and
   of pause (pausing stops the runners, not bookkeeping). *)
let handle_command ~sw (a : admin) (command : Types.command) =
  let queue = a.a_state.queue in
  match command with
  | Types.Set_boost (id, boost) -> Task_queue.set_boost queue id boost   (* the server stored it *)
  | Types.Workspace_resumed -> Task_queue.wake queue                     (* likewise *)
  | Types.Retry_failed doc_id -> retry_failed a doc_id
  | Types.Recompile_flagged -> recompile_flagged a
  | Types.Add_source { workspace; spec; reply } ->
      (* its first listing is a network fetch: don't hold up other commands *)
      Eio.Fiber.fork ~sw (fun () -> Eio.Promise.resolve reply (add_source a ~workspace spec))
  | Types.Remove_source { workspace; name; reply } -> Eio.Promise.resolve reply (remove_source a ~workspace name)
  | Types.Create_workspace { name; reply } -> Eio.Promise.resolve reply (create_workspace a name)
  | Types.Delete_workspace { workspace; reply } -> Eio.Promise.resolve reply (delete_workspace a workspace)
  | Types.Restore_workspace { workspace; reply } -> Eio.Promise.resolve reply (restore_workspace a workspace)
  | Types.Start_workspace { workspace; mode; reply } -> Eio.Promise.resolve reply (start_workspace a ~workspace mode)
  | Types.Start_trial { workspace; by; docs; chunks; reply } ->
      Eio.Promise.resolve reply (start_trial a ~workspace ~by ~docs ~chunks)
  | Types.Rerun_trial { workspace; trial; stage; reply } ->
      Eio.Promise.resolve reply (rerun_trial a ~workspace ~trial ~stage)
  | Types.Clone_workspace { from; name; reply } ->
      (* adding its sources lists each once, over the network: not in line *)
      Eio.Fiber.fork ~sw (fun () -> Eio.Promise.resolve reply (clone_workspace a ~from name))

let commander ~sw (a : admin) (ctl : Types.pipeline_control) () =
  let handle command =
    match handle_command ~sw a command with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn -> admin_log a "command" (Printf.sprintf "ERROR: %s" (Printexc.to_string exn))
  in
  let rec loop () =
    handle (Eio.Stream.take ctl.commands);
    loop ()
  in
  (* flags set while we were down *)
  Eio.Stream.add ctl.commands Types.Recompile_flagged;
  loop ()

(* --- Main entry point --- *)

let watch ~env ~sw ~cfg ~store ~on_dweet ~on_synthesis ~(sources : Source.t list) ~log_fn
    (ctl : Types.pipeline_control) =
  let s = create_state ~env ~cfg ~store ~on_dweet ~on_synthesis ~sources ~log_fn ctl in
  Eio.Fiber.yield ();   (* let the server start accepting before the heavy startup work *)
  resume s;
  (* the watcher turns sources into docs; what that means for queued work is ours *)
  let hooks : Watcher.hooks =
    { log     = log ~log_fn
    ; queue   = (fun doc doc_id -> enqueue store s.queue doc doc_id Task.Extract)
    ; requeue = (fun doc_id tasks -> Task_queue.push_many s.queue doc_id tasks)
    ; drop    =
        (fun doc_id hash ~also ->
          Task_queue.remove_doc s.queue doc_id;
          Gc.collect ~also s.gc ~doc_id hash)
    }
  in
  let watcher = Watcher.create ~store ~sources ~status:ctl.source_status ~hooks in
  let admin = { a_env = env; a_cfg = cfg; a_state = s; a_watcher = watcher } in
  let llm_runners = List.mapi (fun runner slot () -> llm_runner ~env ~sw ~cfg s ~runner slot) (llm_slots cfg) in
  let local_runners = List.init cfg.local_concurrency (fun _ () -> local_runner ~env ~sw ~cfg s) in
  let watching () = Watcher.run watcher ~clock:s.clock ~paused:ctl.paused in
  [ watching; commander ~sw admin ctl; synth_loop ~cfg s; gc_loop s; pause_watch s ] @ llm_runners @ local_runners
  |> Eio.Fiber.all
