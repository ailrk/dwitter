open Types

type t = {
  db             : Sqlite3.db;
  has_vec        : bool;
  mutable in_txn : bool;
}

(* Attempts a task gets in all (retries with backoff in between, see
   Pipeline.retry_delays) before it is moved to the dead-letter queue
   (status = 'failed').  Waiting for an LLM backend or for a doc's source
   file doesn't count as an attempt. *)
let max_task_attempts = 4

let schema = {|
  CREATE TABLE IF NOT EXISTS doc_texts (
    doc_hash  TEXT PRIMARY KEY,
    text      TEXT NOT NULL,
    method    TEXT NOT NULL,
    cached_at REAL NOT NULL
  );
  CREATE TABLE IF NOT EXISTS docs (
    id              INTEGER PRIMARY KEY AUTOINCREMENT,
    file_name       TEXT    NOT NULL,
    file_path       TEXT    NOT NULL,
    hash            TEXT    NOT NULL UNIQUE,
    status          TEXT    NOT NULL DEFAULT 'pending' CHECK (status IN (@DOC_STATUSES@)),
    source          TEXT    NOT NULL DEFAULT '',  -- name of the source its location is in
    pass_count      INTEGER NOT NULL DEFAULT 0,
    pass_started_at REAL    NOT NULL DEFAULT 0,
    needs_recompile INTEGER NOT NULL DEFAULT 0,
    lang            TEXT    NOT NULL DEFAULT 'en',
    boost           INTEGER NOT NULL DEFAULT 0,
    created_at      REAL    NOT NULL
  );
  CREATE TABLE IF NOT EXISTS pois (
    id             INTEGER PRIMARY KEY AUTOINCREMENT,
    doc_hash       TEXT    NOT NULL,
    chunk_idx      INTEGER NOT NULL DEFAULT -1,
    fact           TEXT    NOT NULL,
    why            TEXT    NOT NULL,
    hook           TEXT    NOT NULL,
    tags           TEXT    NOT NULL,
    corrections    TEXT,
    synthesized_at REAL,
    created_at     REAL    NOT NULL
  );
  CREATE TABLE IF NOT EXISTS dweets (
    id         INTEGER PRIMARY KEY AUTOINCREMENT,
    poi_id     INTEGER,
    content    TEXT    NOT NULL,
    tags       TEXT    NOT NULL,
    doc_id     INTEGER NOT NULL,
    created_at REAL    NOT NULL,
    status     TEXT    NOT NULL DEFAULT 'queued' CHECK (status IN ('queued','posted','flagged')),
    posted_at  REAL,
    diagram    TEXT
  );
  CREATE TABLE IF NOT EXISTS tasks (
    id         INTEGER PRIMARY KEY AUTOINCREMENT,
    doc_id     INTEGER NOT NULL,
    kind       TEXT    NOT NULL,
    payload    TEXT    NOT NULL DEFAULT '{}',
    status     TEXT    NOT NULL DEFAULT 'pending' CHECK (status IN (@TASK_STATUSES@)),
    error      TEXT    NOT NULL DEFAULT '',
    attempts   INTEGER NOT NULL DEFAULT 0,
    created_at REAL    NOT NULL,
    updated_at REAL    NOT NULL
  );
  -- What the watcher knows about each source entry, so a restart (or a
  -- collected local copy) never means downloading and hashing it again.
  CREATE TABLE IF NOT EXISTS source_entries (
    source      TEXT NOT NULL,
    entry_id    TEXT NOT NULL,
    name        TEXT NOT NULL,
    fingerprint TEXT NOT NULL,
    hash        TEXT NOT NULL,
    path        TEXT NOT NULL,   -- local file (a source's own file, or its cached copy)
    PRIMARY KEY (source, entry_id)
  );
  CREATE INDEX IF NOT EXISTS source_entries_hash ON source_entries(hash);
  CREATE TABLE IF NOT EXISTS doc_pages (
    doc_id  INTEGER NOT NULL,
    page_n  INTEGER NOT NULL,
    text    TEXT    NOT NULL,
    PRIMARY KEY (doc_id, page_n)
  );
  CREATE TABLE IF NOT EXISTS syntheses (
    id          INTEGER PRIMARY KEY AUTOINCREMENT,
    content     TEXT NOT NULL,
    tags        TEXT NOT NULL,
    source_pois    TEXT NOT NULL,
    source_doc_ids TEXT NOT NULL,
    created_at  REAL NOT NULL,
    diagram     TEXT
  );
  CREATE TABLE IF NOT EXISTS feed_tags (
    item_type TEXT    NOT NULL,
    item_id   INTEGER NOT NULL,
    tag       TEXT    NOT NULL
  );
  CREATE UNIQUE INDEX IF NOT EXISTS dweets_poi_id ON dweets(poi_id) WHERE poi_id IS NOT NULL;
  CREATE INDEX IF NOT EXISTS tasks_pending        ON tasks(status, id);
  CREATE INDEX IF NOT EXISTS pois_chunk           ON pois(doc_hash, chunk_idx);
  CREATE INDEX IF NOT EXISTS pois_synthesized     ON pois(doc_hash, synthesized_at);
  CREATE INDEX IF NOT EXISTS tasks_doc            ON tasks(doc_id, status);
  CREATE INDEX IF NOT EXISTS tasks_doc_kind       ON tasks(doc_id, status, kind);
  CREATE INDEX IF NOT EXISTS tasks_kind_status    ON tasks(kind, status);
  CREATE INDEX IF NOT EXISTS dweets_status_time   ON dweets(status, created_at DESC);
  CREATE INDEX IF NOT EXISTS dweets_doc           ON dweets(doc_id, status);
  CREATE INDEX IF NOT EXISTS docs_status          ON docs(status);
  CREATE INDEX IF NOT EXISTS syntheses_created    ON syntheses(created_at DESC);
  CREATE INDEX IF NOT EXISTS feed_tags_tag        ON feed_tags(tag, item_type, item_id);
|}

(* The CHECK constraints come from the OCaml variants, so a misspelled status
   in any SQL write fails loudly instead of silently creating a new state. *)
let schema =
  let sql_list to_string all =
    String.concat "," (List.map (fun t -> "'" ^ to_string t ^ "'") all) in
  schema
  |> Str.global_replace (Str.regexp_string "@DOC_STATUSES@")
       (sql_list Doc_status.to_string Doc_status.all)
  |> Str.global_replace (Str.regexp_string "@TASK_STATUSES@")
       (sql_list Task.Status.to_string Task.Status.all)

let load_sqlite_vec db =
  match Sys.getenv_opt "SQLITE_VEC_PATH" with
  | None -> false
  | Some path ->
    if not (Sqlite3.enable_load_extension db true) then false
    else begin
      let rc = Sqlite3.exec db
        (Printf.sprintf "SELECT load_extension('%s')"
           (String.concat "''" (String.split_on_char '\'' path)))
      in
      ignore (Sqlite3.enable_load_extension db false);
      if rc = Sqlite3.Rc.OK then true
      else begin
        Printf.eprintf "Warning: sqlite-vec load failed: %s\n%!" (Sqlite3.errmsg db);
        false
      end
    end

let open_db path =
  let db = Sqlite3.db_open path in
  ignore (Sqlite3.exec db "PRAGMA journal_mode=WAL");
  ignore (Sqlite3.exec db "PRAGMA synchronous=NORMAL");
  ignore (Sqlite3.exec db "PRAGMA busy_timeout=5000");
  ignore (Sqlite3.exec db "PRAGMA cache_size=-8000");
  let stmt = Sqlite3.prepare db "PRAGMA user_version" in
  ignore (Sqlite3.step stmt);
  let schema_version = Sqlite3.column_int stmt 0 in
  Sqlite3.finalize stmt |> ignore;
  if schema_version = 0 then begin
    if Sqlite3.exec db schema <> Sqlite3.Rc.OK then
      failwith (Printf.sprintf "Schema init failed: %s" (Sqlite3.errmsg db));
    ignore (Sqlite3.exec db "PRAGMA user_version=1")
  end;
  let has_vec = load_sqlite_vec db in
  if has_vec then
    ignore (Sqlite3.exec db
      "CREATE VIRTUAL TABLE IF NOT EXISTS poi_vecs USING vec0(embedding float[768])");
  { db; has_vec; in_txn = false }

let exec_exn db sql =
  match Sqlite3.exec db sql with
  | Sqlite3.Rc.OK -> ()
  | rc -> failwith (Printf.sprintf "SQLite %s failed: %s (%s)" sql
                      (Sqlite3.Rc.to_string rc) (Sqlite3.errmsg db))

(* A store connection is shared by several Eio fibers.  SQLite transactions are
   per-connection, so the body [f] MUST NOT yield (no Eio.Fiber.yield, no I/O,
   no mutex/stream waits): if it did, another fiber's statements would run
   inside this transaction and a ROLLBACK would silently discard them.
   Keep bodies to plain Sqlite3 calls; prefer the batch helpers below. *)
let with_transaction store f =
  if store.in_txn then
    failwith "Store.with_transaction: nested transaction on shared connection";
  exec_exn store.db "BEGIN";
  store.in_txn <- true;
  let rollback () =
    (try exec_exn store.db "ROLLBACK" with _ -> ());
    store.in_txn <- false
  in
  match f () with
  | exception e -> rollback (); raise e
  | v ->
    (match exec_exn store.db "COMMIT" with
     | () -> store.in_txn <- false; v
     | exception e -> rollback (); raise e)

let tags_to_json tags =
  `List (List.map (fun s -> `String s) tags) |> Yojson.Basic.to_string

let tags_of_json s =
  try Yojson.Basic.from_string s
      |> Yojson.Basic.Util.to_list
      |> List.map Yojson.Basic.Util.to_string
  with _ -> []

let col_diagram stmt n =
  match Sqlite3.column stmt n with
  | Sqlite3.Data.TEXT s when s <> "" -> Some s
  | _ -> None

(* --- Docs --- *)

let exec_bind store sql binds =
  let stmt = Sqlite3.prepare store.db sql in
  List.iteri (fun i v -> Sqlite3.bind_text stmt (i + 1) v |> ignore) binds;
  let rc = Sqlite3.step stmt in
  Sqlite3.finalize stmt |> ignore;
  if rc <> Sqlite3.Rc.DONE then
    failwith (Printf.sprintf "SQLite %s failed: %s" sql (Sqlite3.errmsg store.db))

(* Docs are keyed by content hash; inserting a hash that already exists is a
   no-op.  Name/path changes go through [set_doc_location]. *)
let exec_int store sql n =
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 n |> ignore;
  let rc = Sqlite3.step stmt in
  Sqlite3.finalize stmt |> ignore;
  if rc <> Sqlite3.Rc.DONE then
    failwith (Printf.sprintf "SQLite %s failed: %s" sql (Sqlite3.errmsg store.db))

let insert_doc store ~source (doc : doc) =
  let (DocHash h) = doc.hash in
  let sql  = "INSERT OR IGNORE INTO docs (file_name, file_path, hash, source, created_at) VALUES (?,?,?,?,?)" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text   stmt 1 doc.file_name          |> ignore;
  Sqlite3.bind_text   stmt 2 doc.file_path          |> ignore;
  Sqlite3.bind_text   stmt 3 h                      |> ignore;
  Sqlite3.bind_text   stmt 4 source                 |> ignore;
  Sqlite3.bind_double stmt 5 (Unix.gettimeofday ()) |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

(* Point a doc at a new name/path (the source was renamed/moved).
   dweets/syntheses reference docs by id, so they follow automatically. *)
let set_doc_location store (DocHash h) ~source ~file_name ~file_path =
  exec_bind store "UPDATE docs SET file_name = ?, file_path = ?, source = ? WHERE hash = ?"
    [file_name; file_path; source; h]

let get_doc_id store (DocHash h) =
  let sql  = "SELECT id FROM docs WHERE hash = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 h |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW
    then Some (Sqlite3.column_int stmt 0)
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

let get_doc_by_id store doc_id =
  let sql  = "SELECT file_name, file_path, hash FROM docs WHERE id = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      let file_name = Sqlite3.column_text stmt 0 in
      let file_path = Sqlite3.column_text stmt 1 in
      let hash      = DocHash (Sqlite3.column_text stmt 2) in
      Some { file_name; file_path; hash }
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

let update_doc_status store (DocHash h) (status : Doc_status.t) =
  let sql  = "UPDATE docs SET status = ? WHERE hash = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 (Doc_status.to_string status) |> ignore;
  Sqlite3.bind_text stmt 2 h      |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let get_pass_count store (DocHash h) =
  let sql  = "SELECT pass_count FROM docs WHERE hash = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 h |> ignore;
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

let increment_pass_count store (DocHash h) =
  let sql  = "UPDATE docs SET pass_count = pass_count + 1 WHERE hash = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 h |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

(* Mark the start of a compile pass; POIs created after this count as "new". *)
let start_pass store (DocHash h) =
  let stmt = Sqlite3.prepare store.db "UPDATE docs SET pass_started_at = ? WHERE hash = ?" in
  Sqlite3.bind_double stmt 1 (Unix.gettimeofday ()) |> ignore;
  Sqlite3.bind_text   stmt 2 h                      |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

(* POIs inserted (not merged) since the current pass started. *)
let new_pois_this_pass store (DocHash h) =
  let sql = {|SELECT COUNT(*) FROM pois p JOIN docs d ON d.hash = p.doc_hash
              WHERE d.hash = ? AND p.created_at >= d.pass_started_at|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 h |> ignore;
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

(* --- Tasks --- *)

let insert_task store ~doc_id ~(kind : Task.kind) =
  let sql = {|INSERT INTO tasks (doc_id, kind, payload, status, created_at, updated_at)
              VALUES (?,?,?,'pending',?,?)|} in
  let stmt = Sqlite3.prepare store.db sql in
  let now  = Unix.gettimeofday () in
  Sqlite3.bind_int    stmt 1 doc_id                      |> ignore;
  Sqlite3.bind_text   stmt 2 (Task.kind_name kind)       |> ignore;
  Sqlite3.bind_text   stmt 3 (Task.payload_of_kind kind) |> ignore;
  Sqlite3.bind_double stmt 4 now                         |> ignore;
  Sqlite3.bind_double stmt 5 now                         |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore;
  Int64.to_int (Sqlite3.last_insert_rowid store.db)

(* Insert many tasks for one doc atomically.  Returns ids in input order.
   The transaction body is pure SQLite — it cannot yield to other fibers. *)
let insert_tasks store ~doc_id (kinds : Task.kind list) =
  if kinds = [] then []
  else with_transaction store (fun () ->
    List.map (fun kind -> insert_task store ~doc_id ~kind) kinds)

let mark_task_running store id =
  let sql  = "UPDATE tasks SET status='running', updated_at=? WHERE id=?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_double stmt 1 (Unix.gettimeofday ()) |> ignore;
  Sqlite3.bind_int    stmt 2 id                     |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let mark_task_done store id =
  let sql  = "UPDATE tasks SET status='done', updated_at=? WHERE id=?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_double stmt 1 (Unix.gettimeofday ()) |> ignore;
  Sqlite3.bind_int    stmt 2 id                     |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

(* Record a task failure.  Bumps the attempt counter; while attempts remain the
   task goes back to 'pending' (caller re-queues it after a backoff), otherwise
   it is parked in the dead-letter queue as 'failed'.
   Returns [`Retry attempts] or [`Dead]. *)
let record_task_failure store id msg =
  let sql = {|UPDATE tasks
              SET attempts   = attempts + 1,
                  status     = CASE WHEN attempts + 1 < ? THEN 'pending' ELSE 'failed' END,
                  error      = ?,
                  updated_at = ?
              WHERE id = ?
              RETURNING attempts, status|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int    stmt 1 max_task_attempts       |> ignore;
  Sqlite3.bind_text   stmt 2 msg                     |> ignore;
  Sqlite3.bind_double stmt 3 (Unix.gettimeofday ())  |> ignore;
  Sqlite3.bind_int    stmt 4 id                      |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      let attempts = Sqlite3.column_int  stmt 0 in
      let status   = Sqlite3.column_text stmt 1 in
      if status = Task.Status.(to_string Pending) then `Retry attempts else `Dead
    else `Dead
  in
  Sqlite3.finalize stmt |> ignore;
  result

let reset_running_tasks store =
  ignore (Sqlite3.exec store.db
    "UPDATE tasks SET status='pending', updated_at=unixepoch() WHERE status='running'")

let task_kind_exists store doc_id kind_name =
  let sql  = "SELECT 1 FROM tasks WHERE doc_id = ? AND kind = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int  stmt 1 doc_id    |> ignore;
  Sqlite3.bind_text stmt 2 kind_name |> ignore;
  let found = Sqlite3.step stmt = Sqlite3.Rc.ROW in
  Sqlite3.finalize stmt |> ignore;
  found

let any_task_exists store doc_id =
  let sql  = "SELECT 1 FROM tasks WHERE doc_id = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let found = Sqlite3.step stmt = Sqlite3.Rc.ROW in
  Sqlite3.finalize stmt |> ignore;
  found

let failed_task_count store doc_id =
  let stmt = Sqlite3.prepare store.db
    "SELECT COUNT(*) FROM tasks WHERE doc_id = ? AND status = 'failed'" in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

let pending_task_count store doc_id =
  let sql  = "SELECT COUNT(*) FROM tasks WHERE doc_id = ? AND status IN ('pending','running')" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

(* Stored tasks matching [where], with their docs, as queue entries.  A row
   whose kind or payload no longer parses is reported and skipped. *)
let load_tasks store ~where ~bind =
  let sql = Printf.sprintf {|
    SELECT t.id, t.doc_id, t.kind, t.payload, d.file_name, d.file_path, d.hash
    FROM tasks t
    JOIN docs d ON d.id = t.doc_id
    WHERE %s
    ORDER BY t.id|} where in
  let stmt = Sqlite3.prepare store.db sql in
  bind stmt;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let id     = Sqlite3.column_int  stmt 0 in
    let doc_id = Sqlite3.column_int  stmt 1 in
    let name   = Sqlite3.column_text stmt 2 in
    match Task.kind_of_name_payload name (Sqlite3.column_text stmt 3) with
    | None -> Printf.eprintf "  task %d: unknown kind or payload '%s', skipped\n%!" id name
    | Some kind ->
      let doc = { file_name = Sqlite3.column_text stmt 4;
                  file_path = Sqlite3.column_text stmt 5;
                  hash      = DocHash (Sqlite3.column_text stmt 6) } in
      rows := { Task.id; doc; doc_id; kind } :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

let load_pending_tasks store =
  load_tasks store ~where:"t.status = 'pending'" ~bind:ignore

(* Move dead-lettered tasks back to 'pending' with a fresh attempt budget,
   and their docs to 'processing'.  [doc_id = None] requeues every failed
   task.  Returns the requeued tasks, for the in-memory queue. *)
let requeue_failed store ~doc_id =
  let where, bind = match doc_id with
    | None   -> "t.status = 'failed' AND d.status <> 'removed'", ignore
    | Some d -> "t.status = 'failed' AND d.status <> 'removed' AND t.doc_id = ?",
                (fun stmt -> Sqlite3.bind_int stmt 1 d |> ignore)
  in
  with_transaction store (fun () ->
    let tasks = load_tasks store ~where ~bind in
    let upd  = Sqlite3.prepare store.db
      "UPDATE tasks SET status='pending', attempts=0, error='', updated_at=? WHERE id=?" in
    let now  = Unix.gettimeofday () in
    List.iter (fun (t : Task.t) ->
      ignore (Sqlite3.reset upd);
      Sqlite3.bind_double upd 1 now  |> ignore;
      Sqlite3.bind_int    upd 2 t.id |> ignore;
      ignore (Sqlite3.step upd)
    ) tasks;
    Sqlite3.finalize upd |> ignore;
    List.sort_uniq compare (List.map (fun (t : Task.t) -> t.doc_id) tasks)
    |> List.iter (fun d -> exec_int store "UPDATE docs SET status = 'processing' WHERE id = ?" d);
    tasks)

(* --- Source entries --- *)

type source_entry = {
  se_id          : string;
  se_name        : string;
  se_fingerprint : string;
  se_hash        : doc_hash;
  se_path        : string;
}

let load_source_entries store ~source =
  let stmt = Sqlite3.prepare store.db
    "SELECT entry_id, name, fingerprint, hash, path FROM source_entries WHERE source = ?" in
  Sqlite3.bind_text stmt 1 source |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    rows := { se_id = Sqlite3.column_text stmt 0; se_name = Sqlite3.column_text stmt 1;
              se_fingerprint = Sqlite3.column_text stmt 2;
              se_hash = DocHash (Sqlite3.column_text stmt 3);
              se_path = Sqlite3.column_text stmt 4 } :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  !rows

let save_source_entry store ~source (e : source_entry) =
  let (DocHash h) = e.se_hash in
  exec_bind store
    {|INSERT INTO source_entries (source, entry_id, name, fingerprint, hash, path)
      VALUES (?, ?, ?, ?, ?, ?)
      ON CONFLICT (source, entry_id) DO UPDATE SET
        name = excluded.name, fingerprint = excluded.fingerprint,
        hash = excluded.hash, path = excluded.path|}
    [source; e.se_id; e.se_name; e.se_fingerprint; h; e.se_path]

let delete_source_entry store ~source ~entry_id =
  exec_bind store "DELETE FROM source_entries WHERE source = ? AND entry_id = ?" [source; entry_id]

(* Will anything still read this content's source file?  Only extraction
   (and, for scans, page counting and per-page OCR, which renders each page
   from the PDF) does, and only before the text is stored: while such a task
   is pending, running, or dead-lettered awaiting a retry — or not queued yet.  Every later stage reads the text from the DB;
   removed docs, and docs whose extraction ran but found too little text,
   need nothing. *)
let needs_source_sql = {|
  d.status <> 'removed'
  AND NOT EXISTS (SELECT 1 FROM doc_texts t WHERE t.doc_hash = d.hash)
  AND (NOT EXISTS (SELECT 1 FROM tasks k WHERE k.doc_id = d.id)
       OR EXISTS (SELECT 1 FROM tasks k WHERE k.doc_id = d.id
                  AND k.kind IN ('extract', 'render', 'ocr_page')
                  AND k.status IN ('pending', 'running', 'failed')))|}

let doc_needs_source store (DocHash h) =
  let stmt = Sqlite3.prepare store.db
    ("SELECT 1 FROM docs d WHERE d.hash = ? AND " ^ needs_source_sql) in
  Sqlite3.bind_text stmt 1 h |> ignore;
  let r = Sqlite3.step stmt = Sqlite3.Rc.ROW in
  Sqlite3.finalize stmt |> ignore;
  r

(* --- Garbage collection --- *)

let column_strings store sql bind =
  let stmt = Sqlite3.prepare store.db sql in
  bind stmt;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do rows := Sqlite3.column_text stmt 0 :: !rows done;
  Sqlite3.finalize stmt |> ignore;
  !rows

(* Local files of the entries holding [hash]. *)
let entry_paths store (DocHash h) =
  column_strings store "SELECT path FROM source_entries WHERE hash = ?"
    (fun st -> Sqlite3.bind_text st 1 h |> ignore)

(* Local files some doc will still read. *)
let needed_entry_paths store =
  column_strings store
    ("SELECT e.path FROM source_entries e JOIN docs d ON d.hash = e.hash WHERE "
     ^ needs_source_sql) ignore

(* Hashes whose OCR work dir is in use: extraction / rendering / OCR pending
   or running, or rendering / OCR dead-lettered and waiting for a retry. *)
let work_dir_hashes store =
  column_strings store
    {|SELECT DISTINCT d.hash FROM docs d JOIN tasks k ON k.doc_id = d.id
      WHERE (k.kind IN ('extract', 'render', 'ocr_page') AND k.status IN ('pending', 'running'))
         OR (k.kind IN ('render', 'ocr_page') AND k.status = 'failed')|} ignore

(* -> number of page texts deleted *)
let delete_doc_pages store doc_id =
  let stmt = Sqlite3.prepare store.db "DELETE FROM doc_pages WHERE doc_id = ?" in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore;
  Sqlite3.changes store.db

(* Page texts of docs whose full text is stored, or that were removed. *)
let prune_doc_pages store =
  ignore (Sqlite3.exec store.db
    {|DELETE FROM doc_pages WHERE doc_id IN (
        SELECT d.id FROM docs d
        WHERE d.status = 'removed'
           OR EXISTS (SELECT 1 FROM doc_texts t WHERE t.doc_hash = d.hash))|});
  Sqlite3.changes store.db

(* Forget entries of sources that are no longer configured. *)
let delete_source_entries_except store ~sources =
  if sources = [] then ignore (Sqlite3.exec store.db "DELETE FROM source_entries")
  else
    exec_bind store
      (Printf.sprintf "DELETE FROM source_entries WHERE source NOT IN (%s)"
         (String.concat "," (List.map (fun _ -> "?") sources)))
      sources

(* --- Doc lifecycle ---
   A doc is 'removed' when no source holds its content any more.  Its pending
   tasks become 'cancelled' (posts/POIs/syntheses stay); if the content comes
   back, [revive_doc] puts them back to 'pending'. *)

let get_doc_status store doc_id =
  let stmt = Sqlite3.prepare store.db "SELECT status FROM docs WHERE id = ?" in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let st = if Sqlite3.step stmt = Sqlite3.Rc.ROW
           then Some (Doc_status.of_string (Sqlite3.column_text stmt 0)) else None in
  Sqlite3.finalize stmt |> ignore;
  st

(* Returns the number of tasks cancelled. *)
let mark_doc_removed store doc_id =
  with_transaction store (fun () ->
    exec_int store "UPDATE docs SET status = 'removed' WHERE id = ?" doc_id;
    exec_int store
      "UPDATE tasks SET status = 'cancelled', updated_at = unixepoch() \
       WHERE doc_id = ? AND status = 'pending'" doc_id;
    Sqlite3.changes store.db)

(* Put a task back to 'pending' without charging an attempt (the backend was
   down, not the task's fault). *)
let mark_task_pending store id =
  exec_int store "UPDATE tasks SET status = 'pending', updated_at = unixepoch() WHERE id = ?" id

(* Dead-letter a task at once, without retries: it ran, but its result is
   unusable and running it again would give the same. *)
let mark_task_dead store id msg =
  let stmt = Sqlite3.prepare store.db
    "UPDATE tasks SET status = 'failed', attempts = ?, error = ?, updated_at = ? WHERE id = ?" in
  Sqlite3.bind_int    stmt 1 max_task_attempts       |> ignore;
  Sqlite3.bind_text   stmt 2 msg                     |> ignore;
  Sqlite3.bind_double stmt 3 (Unix.gettimeofday ())  |> ignore;
  Sqlite3.bind_int    stmt 4 id                      |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

(* A doc's OCR produced nothing usable.  Forget the pages and their tasks and
   record a dead-lettered Render task carrying [error], in one step: the doc
   shows as failed, and retrying it re-renders the pages and OCRs them all
   again (e.g. after switching the OCR model) instead of re-running one page
   whose image is gone. *)
let reset_ocr_as_failed store doc_id ~error =
  with_transaction store (fun () ->
    exec_int store "DELETE FROM doc_pages WHERE doc_id = ?" doc_id;
    let del = Sqlite3.prepare store.db "DELETE FROM tasks WHERE doc_id = ? AND kind = ?" in
    Sqlite3.bind_int  del 1 doc_id |> ignore;
    Sqlite3.bind_text del 2 Task.Name.ocr_page |> ignore;
    ignore (Sqlite3.step del);
    Sqlite3.finalize del |> ignore;
    let ins = Sqlite3.prepare store.db
      {|INSERT INTO tasks (doc_id, kind, payload, status, error, attempts, created_at, updated_at)
        VALUES (?, ?, ?, 'failed', ?, ?, ?, ?)|} in
    let now = Unix.gettimeofday () in
    Sqlite3.bind_int    ins 1 doc_id |> ignore;
    Sqlite3.bind_text   ins 2 (Task.kind_name Task.Render) |> ignore;
    Sqlite3.bind_text   ins 3 (Task.payload_of_kind Task.Render) |> ignore;
    Sqlite3.bind_text   ins 4 error |> ignore;
    Sqlite3.bind_int    ins 5 max_task_attempts |> ignore;
    Sqlite3.bind_double ins 6 now |> ignore;
    Sqlite3.bind_double ins 7 now |> ignore;
    ignore (Sqlite3.step ins);
    Sqlite3.finalize ins |> ignore)

let mark_task_cancelled store id =
  exec_int store
    "UPDATE tasks SET status = 'cancelled', updated_at = unixepoch() WHERE id = ?" id

(* Undo [mark_doc_removed].  Returns the requeued tasks (push them onto the
   in-memory queue); the doc's status reflects what is left to do. *)
let revive_doc store doc_id =
  with_transaction store (fun () ->
    let tasks = load_tasks store
      ~where:"t.status = 'cancelled' AND t.doc_id = ?"
      ~bind:(fun stmt -> Sqlite3.bind_int stmt 1 doc_id |> ignore) in
    exec_int store
      "UPDATE tasks SET status = 'pending', updated_at = unixepoch() \
       WHERE doc_id = ? AND status = 'cancelled'" doc_id;
    exec_int store
      {|UPDATE docs SET status = CASE
          WHEN EXISTS (SELECT 1 FROM tasks WHERE doc_id = ?1 AND status IN ('pending','running'))
            THEN 'processing'
          WHEN EXISTS (SELECT 1 FROM tasks WHERE doc_id = ?1 AND status = 'failed')
            THEN 'failed'
          ELSE 'done' END
        WHERE id = ?1|} doc_id;
    tasks)

(* (id, hash, source) of every doc not yet marked removed. *)
let live_docs store =
  let stmt = Sqlite3.prepare store.db "SELECT id, hash, source FROM docs WHERE status <> 'removed'" in
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    rows := (Sqlite3.column_int stmt 0, DocHash (Sqlite3.column_text stmt 1),
             Sqlite3.column_text stmt 2) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  !rows

(* --- POIs --- *)

(* Within the same (doc_hash, chunk_idx), if an existing POI has a similar fact,
   merge it (pick longer fields, union tags) and return None.
   Otherwise insert a new POI and return Some id. *)
let insert_poi_merge store (DocHash h) chunk_idx (p : poi) =
  let sql_sel = "SELECT id, fact, why, hook, tags FROM pois WHERE doc_hash = ? AND chunk_idx = ?" in
  let stmt    = Sqlite3.prepare store.db sql_sel in
  Sqlite3.bind_text stmt 1 h         |> ignore;
  Sqlite3.bind_int  stmt 2 chunk_idx |> ignore;
  let candidates = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let id   = Sqlite3.column_int  stmt 0 in
    let fact = Sqlite3.column_text stmt 1 in
    let why  = Sqlite3.column_text stmt 2 in
    let hook = Sqlite3.column_text stmt 3 in
    let tags = tags_of_json (Sqlite3.column_text stmt 4) in
    candidates := (id, { fact; why; hook; tags }) :: !candidates
  done;
  Sqlite3.finalize stmt |> ignore;
  match List.find_opt (fun (_, q) -> Generate.similar p.fact q.fact) !candidates with
  | Some (existing_id, existing_poi) ->
    let merged  = Generate.merge_pois existing_poi p in
    let sql_upd = "UPDATE pois SET fact=?, why=?, hook=?, tags=? WHERE id=?" in
    let upd     = Sqlite3.prepare store.db sql_upd in
    Sqlite3.bind_text upd 1 merged.fact                |> ignore;
    Sqlite3.bind_text upd 2 merged.why                 |> ignore;
    Sqlite3.bind_text upd 3 merged.hook                |> ignore;
    Sqlite3.bind_text upd 4 (tags_to_json merged.tags) |> ignore;
    Sqlite3.bind_int  upd 5 existing_id                |> ignore;
    ignore (Sqlite3.step upd);
    Sqlite3.finalize upd |> ignore;
    None
  | None ->
    let sql_ins = "INSERT INTO pois (doc_hash, chunk_idx, fact, why, hook, tags, created_at) VALUES (?,?,?,?,?,?,?)" in
    let ins = Sqlite3.prepare store.db sql_ins in
    Sqlite3.bind_text   ins 1 h                      |> ignore;
    Sqlite3.bind_int    ins 2 chunk_idx              |> ignore;
    Sqlite3.bind_text   ins 3 p.fact                 |> ignore;
    Sqlite3.bind_text   ins 4 p.why                  |> ignore;
    Sqlite3.bind_text   ins 5 p.hook                 |> ignore;
    Sqlite3.bind_text   ins 6 (tags_to_json p.tags)  |> ignore;
    Sqlite3.bind_double ins 7 (Unix.gettimeofday ()) |> ignore;
    ignore (Sqlite3.step ins);
    Sqlite3.finalize ins |> ignore;
    Some (Int64.to_int (Sqlite3.last_insert_rowid store.db))

let get_poi_by_id store id =
  let sql  = "SELECT fact, why, hook, tags FROM pois WHERE id = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 id |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      let fact = Sqlite3.column_text stmt 0 in
      let why  = Sqlite3.column_text stmt 1 in
      let hook = Sqlite3.column_text stmt 2 in
      let tags = tags_of_json (Sqlite3.column_text stmt 3) in
      Some { fact; why; hook; tags }
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

let mark_poi_synthesized store poi_id =
  let sql  = "UPDATE pois SET synthesized_at = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_double stmt 1 (Unix.gettimeofday ()) |> ignore;
  Sqlite3.bind_int    stmt 2 poi_id                 |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

(* Every POI that went into a synthesis is used, not just its seed: a used
   POI won't seed another synthesis of nearly the same material. *)
let mark_pois_synthesized store ids =
  with_transaction store (fun () -> List.iter (mark_poi_synthesized store) ids)

(* The existing synthesis sharing the most POIs with [ids]:
   Some (synthesis id, shared count), or None if none shares any. *)
let max_synthesis_overlap store ids =
  if ids = [] then None
  else begin
    let sql = Printf.sprintf
        {|SELECT s.id, COUNT(*) FROM syntheses s, json_each(s.source_pois) j
          WHERE j.value IN (%s) GROUP BY s.id ORDER BY 2 DESC LIMIT 1|}
        (String.concat "," (List.map string_of_int ids)) in
    let stmt = Sqlite3.prepare store.db sql in
    let r = if Sqlite3.step stmt = Sqlite3.Rc.ROW
      then Some (Sqlite3.column_int stmt 0, Sqlite3.column_int stmt 1) else None in
    Sqlite3.finalize stmt |> ignore;
    r
  end

let add_poi_correction store poi_id correction =
  let sql_get = "SELECT COALESCE(corrections, '[]') FROM pois WHERE id = ? LIMIT 1" in
  let stmt    = Sqlite3.prepare store.db sql_get in
  Sqlite3.bind_int stmt 1 poi_id |> ignore;
  let cur_json =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_text stmt 0 else "[]"
  in
  Sqlite3.finalize stmt |> ignore;
  let cur = try Yojson.Basic.from_string cur_json
                |> Yojson.Basic.Util.to_list
                |> List.map Yojson.Basic.Util.to_string
            with _ -> [] in
  let new_json =
    `List (List.map (fun s -> `String s) (cur @ [correction]))
    |> Yojson.Basic.to_string
  in
  let sql_upd = "UPDATE pois SET corrections = ? WHERE id = ?" in
  let upd = Sqlite3.prepare store.db sql_upd in
  Sqlite3.bind_text upd 1 new_json |> ignore;
  Sqlite3.bind_int  upd 2 poi_id   |> ignore;
  ignore (Sqlite3.step upd);
  Sqlite3.finalize upd |> ignore

let get_chunk_corrections store (DocHash h) chunk_idx =
  let sql  = {|SELECT corrections FROM pois
               WHERE doc_hash = ? AND chunk_idx = ? AND corrections IS NOT NULL|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 h         |> ignore;
  Sqlite3.bind_int  stmt 2 chunk_idx |> ignore;
  let all = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let json = Sqlite3.column_text stmt 0 in
    let cs = try Yojson.Basic.from_string json
                 |> Yojson.Basic.Util.to_list
                 |> List.map Yojson.Basic.Util.to_string
             with _ -> [] in
    all := !all @ cs
  done;
  Sqlite3.finalize stmt |> ignore;
  !all

(* Flag a dweet: change its status, store the correction on its source POI,
   and mark the doc for recompile on the next watcher tick. *)
let flag_dweet store dweet_id comment =
  let sql_poi = "SELECT poi_id FROM dweets WHERE id = ? LIMIT 1" in
  let stmt    = Sqlite3.prepare store.db sql_poi in
  Sqlite3.bind_int stmt 1 dweet_id |> ignore;
  let poi_id_opt =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      match Sqlite3.column stmt 0 with
      | Sqlite3.Data.INT i -> Some (Int64.to_int i)
      | _                  -> None
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  let sql_flag = "UPDATE dweets SET status = 'flagged' WHERE id = ?" in
  let sf = Sqlite3.prepare store.db sql_flag in
  Sqlite3.bind_int sf 1 dweet_id |> ignore;
  ignore (Sqlite3.step sf);
  Sqlite3.finalize sf |> ignore;
  (match poi_id_opt with
  | None        -> ()
  | Some poi_id ->
    if String.length (String.trim comment) > 0 then
      add_poi_correction store poi_id comment;
    let sql_hash = "SELECT doc_hash FROM pois WHERE id = ? LIMIT 1" in
    let sh = Sqlite3.prepare store.db sql_hash in
    Sqlite3.bind_int sh 1 poi_id |> ignore;
    let hash_opt =
      if Sqlite3.step sh = Sqlite3.Rc.ROW then Some (Sqlite3.column_text sh 0) else None
    in
    Sqlite3.finalize sh |> ignore;
    (match hash_opt with
    | None   -> ()
    | Some h ->
      let sql_nr = "UPDATE docs SET needs_recompile = 1 WHERE hash = ?" in
      let sn = Sqlite3.prepare store.db sql_nr in
      Sqlite3.bind_text sn 1 h |> ignore;
      ignore (Sqlite3.step sn);
      Sqlite3.finalize sn |> ignore))

let docs_needing_recompile store =
  let sql  = "SELECT id, file_name, file_path, hash FROM docs WHERE needs_recompile = 1" in
  let stmt = Sqlite3.prepare store.db sql in
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let doc_id    = Sqlite3.column_int  stmt 0 in
    let file_name = Sqlite3.column_text stmt 1 in
    let file_path = Sqlite3.column_text stmt 2 in
    let hash      = DocHash (Sqlite3.column_text stmt 3) in
    rows := (doc_id, { file_name; file_path; hash }) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

let set_needs_recompile store (DocHash h) v =
  let sql  = "UPDATE docs SET needs_recompile = ? WHERE hash = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int  stmt 1 (if v then 1 else 0) |> ignore;
  Sqlite3.bind_text stmt 2 h                     |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let set_doc_boost store doc_id (b : Boost.t) =
  let sql  = "UPDATE docs SET boost = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 (Boost.to_int b) |> ignore;
  Sqlite3.bind_int stmt 2 doc_id |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let get_all_boosts store =
  let sql  = "SELECT id, boost FROM docs WHERE boost != 0" in
  let stmt = Sqlite3.prepare store.db sql in
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let doc_id = Sqlite3.column_int stmt 0 in
    let boost  = Boost.of_int (Sqlite3.column_int stmt 1) in
    rows := (doc_id, boost) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  !rows

let set_doc_lang store doc_id lang =
  let sql  = "UPDATE docs SET lang = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 lang   |> ignore;
  Sqlite3.bind_int  stmt 2 doc_id |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let get_doc_lang store doc_id =
  let sql  = "SELECT lang FROM docs WHERE id = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let lang = if Sqlite3.step stmt = Sqlite3.Rc.ROW
             then Sqlite3.column_text stmt 0
             else "en" in
  Sqlite3.finalize stmt |> ignore;
  lang

(* Returns the POI along with its source chunk text, document filename and id. *)
let get_poi_chunk store poi_id =
  let sql = {|SELECT p.fact, p.why, p.hook, p.tags, p.chunk_idx, dt.text, d.file_name, d.id
              FROM pois p
              JOIN doc_texts dt ON dt.doc_hash = p.doc_hash
              JOIN docs d       ON d.hash       = p.doc_hash
              WHERE p.id = ? LIMIT 1|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 poi_id |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then begin
      let fact      = Sqlite3.column_text stmt 0 in
      let why       = Sqlite3.column_text stmt 1 in
      let hook      = Sqlite3.column_text stmt 2 in
      let tags      = tags_of_json (Sqlite3.column_text stmt 3) in
      let chunk_idx = Sqlite3.column_int  stmt 4 in
      let doc_text  = Sqlite3.column_text stmt 5 in
      let doc_name  = Sqlite3.column_text stmt 6 in
      let doc_id    = Sqlite3.column_int  stmt 7 in
      let poi       = { fact; why; hook; tags } in
      let chunks    = Generate.chunk_text doc_text in
      let chunk     = Option.value ~default:doc_text (List.nth_opt chunks chunk_idx) in
      Some (poi, chunk, doc_name, doc_id)
    end else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

(* --- Vector store (requires sqlite-vec) --- *)

let upsert_poi_vec store poi_id json_vec =
  let del = Sqlite3.prepare store.db "DELETE FROM poi_vecs WHERE rowid = ?" in
  Sqlite3.bind_int del 1 poi_id |> ignore;
  ignore (Sqlite3.step del);
  Sqlite3.finalize del |> ignore;
  let ins = Sqlite3.prepare store.db
    "INSERT INTO poi_vecs(rowid, embedding) VALUES (?, vec_f32(?))" in
  Sqlite3.bind_int  ins 1 poi_id  |> ignore;
  Sqlite3.bind_text ins 2 json_vec |> ignore;
  ignore (Sqlite3.step ins);
  Sqlite3.finalize ins |> ignore

let get_poi_embedding store poi_id =
  let sql  = "SELECT embedding FROM poi_vecs WHERE rowid = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 poi_id |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      match Sqlite3.column stmt 0 with
      | Sqlite3.Data.BLOB b -> Some b
      | _ -> None
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

(* KNN search: returns (poi_id, distance) list, excluding exclude_id. *)
let find_similar_pois store ~exclude_id ~limit emb_blob =
  let sql = {|SELECT rowid, distance FROM poi_vecs
              WHERE embedding MATCH ? ORDER BY distance LIMIT ?|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.BLOB emb_blob) |> ignore;
  Sqlite3.bind_int stmt 2 (limit + 1) |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let id   = Sqlite3.column_int stmt 0 in
    let dist = Sqlite3.column_double stmt 1 in
    if id <> exclude_id then rows := (id, dist) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows |> List.filteri (fun i _ -> i < limit)

(* Return poi_id + doc_id pairs ready for synthesis:
   unsynth'd, doc has >= 2 POIs, no pending/running task already queued.
   Random order so each loop tick covers different seeds. *)
let find_synthesis_seeds store ~limit =
  let sql = {|SELECT p.id, d.id
              FROM pois p JOIN docs d ON d.hash = p.doc_hash
              WHERE p.synthesized_at IS NULL
              AND d.status <> 'removed'
              AND (SELECT COUNT(*) FROM pois p2 WHERE p2.doc_hash = p.doc_hash) >= 2
              AND NOT EXISTS (
                SELECT 1 FROM tasks t
                WHERE t.kind = ?
                AND t.status IN ('pending','running')
                AND CAST(json_extract(t.payload, '$.poi_id') AS INTEGER) = p.id
              )
              ORDER BY RANDOM() LIMIT ?|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 Task.Name.synthesize |> ignore;
  Sqlite3.bind_int  stmt 2 limit |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let poi_id = Sqlite3.column_int stmt 0 in
    let doc_id = Sqlite3.column_int stmt 1 in
    rows := (poi_id, doc_id) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

(* Same-doc companions for a seed POI: prefer nearby chunks (adjacent sections
   are more thematically related), include already-synthesised POIs as context. *)
(* POIs of the same doc to synthesize with [poi_id]: ones not yet used in a
   synthesis first, then by distance in the doc. *)
let find_same_doc_companions store poi_id ~limit =
  let sql = {|SELECT p2.id FROM pois p
              JOIN pois p2 ON p2.doc_hash = p.doc_hash AND p2.id <> p.id
              WHERE p.id = ?
              ORDER BY (p2.synthesized_at IS NOT NULL) ASC,
                       ABS(p2.chunk_idx - p.chunk_idx) ASC, p2.id ASC
              LIMIT ?|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 poi_id |> ignore;
  Sqlite3.bind_int stmt 2 limit  |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    rows := Sqlite3.column_int stmt 0 :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

let embedded_doc_count store =
  let sql = "SELECT COUNT(DISTINCT doc_hash) FROM pois WHERE EXISTS (SELECT 1 FROM poi_vecs WHERE rowid = pois.id)" in
  let stmt = Sqlite3.prepare store.db sql in
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

let embedded_poi_count store =
  let sql = "SELECT COUNT(*) FROM poi_vecs" in
  let stmt = Sqlite3.prepare store.db sql in
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

(* --- Syntheses --- *)

let pois_to_json ids =
  `List (List.map (fun i -> `Int i) ids) |> Yojson.Basic.to_string

let pois_of_json s =
  try Yojson.Basic.from_string s
      |> Yojson.Basic.Util.to_list
      |> List.map Yojson.Basic.Util.to_int
  with _ -> []

let insert_item_tags store item_type item_id tags =
  let sql = "INSERT INTO feed_tags(item_type, item_id, tag) VALUES (?,?,?)" in
  let stmt = Sqlite3.prepare store.db sql in
  List.iter (fun tag ->
    Sqlite3.bind_text stmt 1 item_type |> ignore;
    Sqlite3.bind_int  stmt 2 item_id   |> ignore;
    Sqlite3.bind_text stmt 3 (String.lowercase_ascii tag) |> ignore;
    ignore (Sqlite3.step stmt);
    ignore (Sqlite3.reset stmt)
  ) tags;
  Sqlite3.finalize stmt |> ignore

(* SQL expression: JSON array of current doc names for a synthesis row
   aliased [alias] (syntheses store doc ids, names live in docs). *)
let synth_doc_names alias =
  Printf.sprintf
    {|(SELECT json_group_array(dd.file_name)
        FROM json_each(%s.source_doc_ids) j JOIN docs dd ON dd.id = j.value)|} alias

let insert_synthesis store ~source_pois ~source_doc_ids ~source_docs (s : synthesis) =
  let sql = {|INSERT INTO syntheses (content, tags, source_pois, source_doc_ids, created_at, diagram)
              VALUES (?,?,?,?,?,?)|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text   stmt 1 s.content                  |> ignore;
  Sqlite3.bind_text   stmt 2 (tags_to_json s.tags)      |> ignore;
  Sqlite3.bind_text   stmt 3 (pois_to_json source_pois) |> ignore;
  Sqlite3.bind_text   stmt 4 (pois_to_json source_doc_ids) |> ignore;
  Sqlite3.bind_double stmt 5 s.created_at               |> ignore;
  (match s.diagram with
  | None   -> Sqlite3.bind stmt 6 Sqlite3.Data.NULL
  | Some d -> Sqlite3.bind_text stmt 6 d)                    |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore;
  let id = Int64.to_int (Sqlite3.last_insert_rowid store.db) in
  insert_item_tags store "synthesis" id s.tags;
  { s with id; source_pois; source_docs }

let recent_syntheses ?(limit = 20) ?(offset = 0) store =
  let sql = Printf.sprintf
    {|SELECT s.id, s.content, s.tags, s.source_pois, %s, s.created_at, s.diagram
      FROM syntheses s ORDER BY s.created_at DESC LIMIT ? OFFSET ?|} (synth_doc_names "s") in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 limit  |> ignore;
  Sqlite3.bind_int stmt 2 offset |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let id          = Sqlite3.column_int stmt 0 in
    let content     = Sqlite3.column_text stmt 1 in
    let tags        = tags_of_json  (Sqlite3.column_text stmt 2) in
    let source_pois = pois_of_json  (Sqlite3.column_text stmt 3) in
    let source_docs = tags_of_json  (Sqlite3.column_text stmt 4) in
    let created_at  = Sqlite3.column_double stmt 5 in
    let diagram     = col_diagram stmt 6 in
    rows := { id; content; tags; source_pois; source_docs; created_at; diagram } :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

(* --- Dweets --- *)

let get_poi_doc_position store poi_id =
  let sql = {|SELECT CAST(p.chunk_idx AS REAL) /
                     CAST((SELECT MAX(p2.chunk_idx)+1 FROM pois p2 WHERE p2.doc_hash=p.doc_hash) AS REAL)
              FROM pois p WHERE p.id = ?|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 poi_id |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      match Sqlite3.column stmt 0 with
      | Sqlite3.Data.FLOAT f -> Some f
      | _ -> None
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

let insert_dweet store ~poi_id ~doc_id (d : dweet) =
  let sql = {|INSERT OR IGNORE INTO dweets (poi_id, content, tags, doc_id, created_at, diagram)
              VALUES (?,?,?,?,?,?)|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int    stmt 1 poi_id                  |> ignore;
  Sqlite3.bind_text   stmt 2 d.content               |> ignore;
  Sqlite3.bind_text   stmt 3 (tags_to_json d.tags)   |> ignore;
  Sqlite3.bind_int    stmt 4 doc_id                  |> ignore;
  Sqlite3.bind_double stmt 5 d.created_at            |> ignore;
  (match d.diagram with
  | None   -> Sqlite3.bind stmt 6 Sqlite3.Data.NULL
  | Some s -> Sqlite3.bind_text stmt 6 s)             |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore;
  let id = Int64.to_int (Sqlite3.last_insert_rowid store.db) in
  insert_item_tags store "dweet" id d.tags;
  let doc_position = get_poi_doc_position store poi_id in
  { d with id; doc_position }

let recent_dweets ?(limit = 50) ?(offset = 0) store =
  let sql  = {|SELECT d.id, d.content, d.tags, dc.file_name, d.created_at, d.diagram
                FROM dweets d JOIN docs dc ON dc.id = d.doc_id
                WHERE d.status='posted' ORDER BY d.posted_at DESC LIMIT ? OFFSET ?|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 limit  |> ignore;
  Sqlite3.bind_int stmt 2 offset |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let id         = Sqlite3.column_int    stmt 0 in
    let content    = Sqlite3.column_text   stmt 1 in
    let tags_json  = Sqlite3.column_text   stmt 2 in
    let source_doc = Sqlite3.column_text   stmt 3 in
    let created_at = Sqlite3.column_double stmt 4 in
    let diagram    = col_diagram           stmt 5 in
    rows := { id; content; tags = tags_of_json tags_json; source_doc; created_at; diagram; doc_position = None } :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

(* --- Filter search --- *)

(* Subsequence fuzzy match (port of the Haskell Text.Fuzzy match).
   Returns a score >= 0 if every character of [pat] appears in [str] in order,
   or None if the match fails.  Consecutive matched characters earn a run bonus
   so "qt" scores higher against "quantum" than "squat". *)
let fuzzy_char pat str =
  let pn = String.length pat and sn = String.length str in
  let rec go pi si score run =
    if pi = pn then Some score
    else if si = sn then None
    else if pat.[pi] = str.[si] then go (pi+1) (si+1) (score + 1 + run) (run + 1)
    else                              go pi     (si+1) score              0
  in
  go 0 0 0 0

(* Split query into words; each word must independently fuzzy-match somewhere
   in [target].  Word order in the query does not matter.  Returns combined
   score or None if any word fails to match. *)
let fuzzy_score query target =
  let t = String.lowercase_ascii target in
  let words = String.split_on_char ' ' (String.lowercase_ascii (String.trim query))
              |> List.filter (fun s -> String.length s > 0) in
  List.fold_left (fun acc word ->
    match acc with
    | None -> None
    | Some total ->
      match fuzzy_char word t with
      | None   -> None
      | Some s -> Some (total + s)
  ) (Some 0) words

let filter_cache_ttl = 60.0

(* Load all distinct doc names and tags from the DB (no caching here). *)
let load_filter_candidates store =
  let doc_stmt = Sqlite3.prepare store.db
    {|SELECT DISTINCT dc.file_name FROM dweets d JOIN docs dc ON dc.id = d.doc_id
      WHERE d.status IN ('posted','queued')|} in
  let docs = ref [] in
  while Sqlite3.step doc_stmt = Sqlite3.Rc.ROW do
    docs := Sqlite3.column_text doc_stmt 0 :: !docs
  done;
  Sqlite3.finalize doc_stmt |> ignore;
  let tag_stmt = Sqlite3.prepare store.db
    {|SELECT DISTINCT je.value FROM dweets, json_each(dweets.tags) AS je
      WHERE dweets.status IN ('posted','queued')|} in
  let tags = ref [] in
  while Sqlite3.step tag_stmt = Sqlite3.Rc.ROW do
    tags := Sqlite3.column_text tag_stmt 0 :: !tags
  done;
  Sqlite3.finalize tag_stmt |> ignore;
  (!docs, !tags)

let search_filters store ~cache ~query =
  if String.trim query = "" then ([], [])
  else begin
    let now = Unix.gettimeofday () in
    let (all_docs, all_tags) =
      match !cache with
      | Some (ts, docs, tags) when now -. ts < filter_cache_ttl -> (docs, tags)
      | _ ->
        let result = load_filter_candidates store in
        cache := Some (now, fst result, snd result);
        result
    in
    let top_n n xs =
      List.filter_map (fun x ->
        Option.map (fun s -> (s, x)) (fuzzy_score query x)) xs
      |> List.sort (fun (a, _) (b, _) -> compare b a)
      |> List.filteri (fun i _ -> i < n)
      |> List.map snd
    in
    (top_n 15 all_docs, top_n 15 all_tags)
  end

(* --- Poster (feed posting queue) --- *)

let queued_count store =
  let stmt = Sqlite3.prepare store.db "SELECT COUNT(*) FROM dweets WHERE status='queued'" in
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore; n

let fetch_one store sql =
  let stmt = Sqlite3.prepare store.db sql in
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then
      let id         = Sqlite3.column_int    stmt 0 in
      let content    = Sqlite3.column_text   stmt 1 in
      let tags_json  = Sqlite3.column_text   stmt 2 in
      let source_doc = Sqlite3.column_text   stmt 3 in
      let created_at = Sqlite3.column_double stmt 4 in
      let diagram    = col_diagram           stmt 5 in
      Some { id; content; tags = tags_of_json tags_json; source_doc; created_at; diagram; doc_position = None }
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

let dequeue_spread store =
  fetch_one store {|
    WITH last_posted AS (
      SELECT doc_id, MAX(posted_at) AS last_at
      FROM dweets WHERE status = 'posted'
      GROUP BY doc_id
    )
    SELECT d.id, d.content, d.tags, dc.file_name, d.created_at, d.diagram
    FROM dweets d
    JOIN docs dc ON dc.id = d.doc_id
    LEFT JOIN last_posted lp ON lp.doc_id = d.doc_id
    WHERE d.status = 'queued'
    ORDER BY COALESCE(lp.last_at, 0) ASC, d.created_at ASC
    LIMIT 1|}


let mark_posted store id =
  let now  = Unix.gettimeofday () in
  let stmt = Sqlite3.prepare store.db
    "UPDATE dweets SET status='posted', posted_at=?, created_at=? WHERE id=?" in
  Sqlite3.bind_double stmt 1 now |> ignore;
  Sqlite3.bind_double stmt 2 now |> ignore;
  Sqlite3.bind_int    stmt 3 id  |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let reset_feed store =
  ignore (Sqlite3.exec store.db
    "UPDATE dweets SET status='queued', posted_at=NULL WHERE status='posted'")

(* --- OCR text cache --- *)

let save_doc_text store (DocHash h) text method_ =
  let sql  = {|INSERT INTO doc_texts (doc_hash, text, method, cached_at)
               VALUES (?,?,?,?)
               ON CONFLICT(doc_hash) DO UPDATE SET
                 text=excluded.text, method=excluded.method, cached_at=excluded.cached_at|} in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text   stmt 1 h                      |> ignore;
  Sqlite3.bind_text   stmt 2 text                   |> ignore;
  Sqlite3.bind_text   stmt 3 method_                |> ignore;
  Sqlite3.bind_double stmt 4 (Unix.gettimeofday ()) |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore

let get_doc_text store (DocHash h) =
  let sql  = "SELECT text FROM doc_texts WHERE doc_hash = ? LIMIT 1" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_text stmt 1 h |> ignore;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW
    then Some (Sqlite3.column_text stmt 0)
    else None
  in
  Sqlite3.finalize stmt |> ignore;
  result

(* --- OCR page accumulation (for fan-in coordination) --- *)

(* Returns true if the row was inserted (i.e. this page is new). *)
let save_page_text store doc_id page_n text =
  let sql  = "INSERT OR IGNORE INTO doc_pages (doc_id, page_n, text) VALUES (?,?,?)" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int  stmt 1 doc_id |> ignore;
  Sqlite3.bind_int  stmt 2 page_n |> ignore;
  Sqlite3.bind_text stmt 3 text   |> ignore;
  ignore (Sqlite3.step stmt);
  Sqlite3.finalize stmt |> ignore;
  Sqlite3.changes store.db = 1

let count_ocr_tasks store doc_id =
  let sql  = "SELECT COUNT(*) FROM tasks WHERE doc_id = ? AND kind = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int  stmt 1 doc_id |> ignore;
  Sqlite3.bind_text stmt 2 Task.Name.ocr_page |> ignore;
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

let count_saved_pages store doc_id =
  let sql  = "SELECT COUNT(*) FROM doc_pages WHERE doc_id = ?" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let n = if Sqlite3.step stmt = Sqlite3.Rc.ROW then Sqlite3.column_int stmt 0 else 0 in
  Sqlite3.finalize stmt |> ignore;
  n

let get_page_texts store doc_id =
  let sql  = "SELECT page_n, text FROM doc_pages WHERE doc_id = ? ORDER BY page_n" in
  let stmt = Sqlite3.prepare store.db sql in
  Sqlite3.bind_int stmt 1 doc_id |> ignore;
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    let page_n = Sqlite3.column_int  stmt 0 in
    let text   = Sqlite3.column_text stmt 1 in
    rows := (page_n, text) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

(* --- Pipeline status (for UI) --- *)

type doc_status_row = {
  doc_id         : int;
  file_name      : string;
  doc_status     : Doc_status.t;
  active_kind    : string;
  pending        : int;
  running        : int;
  done_count     : int;
  failed         : int;
  poi_count      : int;
  dweet_count    : int;
  queue_priority : int;
  pending_kinds  : (string * int) list;
  error          : string;
  updated_at     : float;
  source         : string;   (* the source its location is in *)
  boost          : Boost.t;
}

type feed_item = {
  fi_type         : string;
  fi_id           : int;
  fi_content      : string;
  fi_tags         : string list;
  fi_source_doc   : string;
  fi_source_docs  : string list;
  fi_doc_ids      : int list;      (* dweet: its doc; synthesis: its source docs *)
  fi_created_at   : float;         (* for posted dweets: when they were posted *)
  fi_diagram      : string option;
  fi_doc_position : float option;  (* 0.0–1.0 fraction through the doc; None for syntheses *)
}

(* Position of an item in the feed's publishing order: (created_at, type, id).
   Posted dweets have created_at = posted_at (see [mark_posted]); type and id
   break ties, so the order is total and a cursor names exactly one place. *)
module Cursor = struct
  type t = float * string * int

  let of_item (fi : feed_item) : t = (fi.fi_created_at, fi.fi_type, fi.fi_id)

  (* "<created_at>_d<id>" / "<created_at>_s<id>"; %.17g round-trips the float *)
  let to_string ((t, ty, id) : t) =
    Printf.sprintf "%.17g_%c%d" t (if ty = "synthesis" then 's' else 'd') id

  let of_string s : t option =
    match String.rindex_opt s '_' with
    | None -> None
    | Some i when i + 2 > String.length s - 1 -> None
    | Some i ->
      let ty = match s.[i + 1] with 'd' -> Some "dweet" | 's' -> Some "synthesis" | _ -> None in
      match ty, float_of_string_opt (String.sub s 0 i),
            int_of_string_opt (String.sub s (i + 2) (String.length s - i - 2)) with
      | Some ty, Some t, Some id when Float.is_finite t && id > 0 -> Some (t, ty, id)
      | _ -> None

  let compare = compare
end

(* One column list for every feed query, decoded by [feed_item_of_row].
   Tag joins / WHERE clauses are appended after these FROM clauses. *)
let feed_dweet_select =
  {|SELECT 'dweet' AS type, d.id AS id, d.content AS content, d.tags AS tags,
           dc.file_name AS source_doc, '[]' AS source_docs, json_array(d.doc_id) AS doc_ids,
           d.created_at AS created_at, d.diagram AS diagram, p.chunk_idx AS chunk_idx,
           (SELECT MAX(p2.chunk_idx)+1 FROM pois p2 WHERE p2.doc_hash=p.doc_hash) AS chunk_total
    FROM dweets d JOIN docs dc ON dc.id=d.doc_id LEFT JOIN pois p ON p.id=d.poi_id|}

let feed_synth_select () =
  Printf.sprintf
    {|SELECT 'synthesis' AS type, s.id AS id, s.content AS content, s.tags AS tags,
             '' AS source_doc, %s AS source_docs, s.source_doc_ids AS doc_ids,
             s.created_at AS created_at, s.diagram AS diagram,
             NULL AS chunk_idx, NULL AS chunk_total
      FROM syntheses s|} (synth_doc_names "s")

let feed_item_of_row stmt =
  let doc_position =
    match Sqlite3.column stmt 9, Sqlite3.column stmt 10 with
    | Sqlite3.Data.INT idx, Sqlite3.Data.INT total when total > 0L ->
      Some (Int64.to_float idx /. Int64.to_float total)
    | _ -> None
  in
  {
    fi_type         = Sqlite3.column_text   stmt 0;
    fi_id           = Sqlite3.column_int    stmt 1;
    fi_content      = Sqlite3.column_text   stmt 2;
    fi_tags         = tags_of_json  (Sqlite3.column_text stmt 3);
    fi_source_doc   = Sqlite3.column_text   stmt 4;
    fi_source_docs  = tags_of_json  (Sqlite3.column_text stmt 5);
    fi_doc_ids      = pois_of_json  (Sqlite3.column_text stmt 6);
    fi_created_at   = Sqlite3.column_double stmt 7;
    fi_diagram      = col_diagram           stmt 8;
    fi_doc_position = doc_position;
  }

(* Posted items, newest first.  [cursor]:
   - [`Before c]: items older than c, newest first (paging back);
   - [`After c]:  items newer than c, OLDEST first (catching up in order);
   - [None]: from the newest, skipping [offset] (the web UI's paging). *)
let get_feed store ?cursor ~limit ~offset ~item_type ~tags ~docs () =
  (* Each tag becomes a JOIN against the indexed junction table — O(log n) per tag
     instead of a full-scan json_each correlated subquery. *)
  let dweet_tag_joins =
    List.mapi (fun i _ ->
      Printf.sprintf "JOIN feed_tags ft%d ON ft%d.item_type='dweet' AND ft%d.item_id=d.id AND ft%d.tag=?" i i i i
    ) tags |> String.concat " "
  in
  let synth_tag_joins =
    List.mapi (fun i _ ->
      Printf.sprintf "JOIN feed_tags ft%d ON ft%d.item_type='synthesis' AND ft%d.item_id=s.id AND ft%d.tag=?" i i i i
    ) tags |> String.concat " "
  in
  let dweet_doc_clause =
    if docs = [] then ""
    else " AND (" ^
      String.concat " OR " (List.map (fun _ -> "dc.file_name LIKE ?") docs) ^ ")"
  in
  let synth_doc_clause =
    if docs = [] then ""
    else " AND (" ^
      String.concat " OR " (List.map (fun _ ->
        {|EXISTS (SELECT 1 FROM json_each(s.source_doc_ids) j
                  JOIN docs dd ON dd.id = j.value WHERE dd.file_name LIKE ?)|}) docs) ^ ")"
  in
  let dweet_q = match item_type with
    | Some "synthesis" -> None
    | _ -> Some (Printf.sprintf "%s %s WHERE d.status='posted'%s"
                   feed_dweet_select dweet_tag_joins dweet_doc_clause)
  in
  let synth_q = match item_type with
    | Some "dweet" -> None
    | _ -> Some (Printf.sprintf "%s %s WHERE 1=1%s"
                   (feed_synth_select ()) synth_tag_joins synth_doc_clause)
  in
  let parts = List.filter_map Fun.id [dweet_q; synth_q] in
  if parts = [] then []
  else
    let where, order = match cursor with
      | None             -> "",                                          "DESC"
      | Some (`Before _) -> " WHERE (created_at, type, id) < (?, ?, ?)", "DESC"
      | Some (`After _)  -> " WHERE (created_at, type, id) > (?, ?, ?)", "ASC"
    in
    let sql = Printf.sprintf
        "SELECT * FROM (%s)%s ORDER BY created_at %s, type %s, id %s LIMIT ? OFFSET ?"
        (String.concat " UNION ALL " parts) where order order order in
    let stmt = Sqlite3.prepare store.db sql in
    let pos  = ref 1 in
    let bind_part () =
      List.iter (fun t ->
        Sqlite3.bind_text stmt !pos (String.lowercase_ascii t) |> ignore; incr pos) tags;
      List.iter (fun d ->
        Sqlite3.bind_text stmt !pos ("%" ^ d ^ "%") |> ignore; incr pos) docs
    in
    (match item_type with
    | Some _ -> bind_part ()
    | None   -> bind_part (); bind_part ());
    (match cursor with
     | Some (`Before (t, ty, id) | `After (t, ty, id)) ->
       Sqlite3.bind_double stmt !pos t  |> ignore; incr pos;
       Sqlite3.bind_text   stmt !pos ty |> ignore; incr pos;
       Sqlite3.bind_int    stmt !pos id |> ignore; incr pos
     | None -> ());
    Sqlite3.bind_int stmt !pos limit  |> ignore; incr pos;
    Sqlite3.bind_int stmt !pos offset |> ignore;
    let rows = ref [] in
    while Sqlite3.step stmt = Sqlite3.Rc.ROW do
      rows := feed_item_of_row stmt :: !rows
    done;
    Sqlite3.finalize stmt |> ignore;
    List.rev !rows

let first_feed_row store sql bind =
  let stmt = Sqlite3.prepare store.db sql in
  bind stmt;
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then Some (feed_item_of_row stmt) else None in
  Sqlite3.finalize stmt |> ignore;
  result

let random_feed_item store =
  first_feed_row store
    (Printf.sprintf "SELECT * FROM (%s WHERE d.status = 'posted' UNION ALL %s) ORDER BY RANDOM() LIMIT 1"
       feed_dweet_select (feed_synth_select ()))
    ignore

let get_item_by_id store id item_type =
  let sql = match item_type with
    | "synthesis" -> feed_synth_select () ^ " WHERE s.id = ? LIMIT 1"
    | _           -> feed_dweet_select ^ " WHERE d.id = ? AND d.status = 'posted' LIMIT 1"
  in
  first_feed_row store sql (fun stmt -> Sqlite3.bind_int stmt 1 id |> ignore)

type stats = {
  doc_total      : int;
  doc_processing : int;
  doc_done       : int;
  doc_failed     : int;
  doc_removed    : int;
  task_pending   : int;
  task_running   : int;
  task_done      : int;
  task_failed    : int;
  poi_count      : int;
  dweet_queued   : int;
  dweet_posted   : int;
  dweet_flagged  : int;
  synth_count    : int;
  docs_by_source : (string * int) list;   (* source name -> docs not removed *)
}

let empty_stats = {
  doc_total = 0; doc_processing = 0; doc_done = 0; doc_failed = 0; doc_removed = 0;
  task_pending = 0; task_running = 0; task_done = 0; task_failed = 0;
  poi_count = 0; dweet_queued = 0; dweet_posted = 0; dweet_flagged = 0;
  synth_count = 0; docs_by_source = [];
}

let docs_by_source store =
  let stmt = Sqlite3.prepare store.db
    "SELECT source, COUNT(*) FROM docs WHERE status <> 'removed' GROUP BY source ORDER BY source" in
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    rows := (Sqlite3.column_text stmt 0, Sqlite3.column_int stmt 1) :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows

let get_stats store =
  (* 5 single-pass scans instead of 13 scalar subqueries *)
  let sql = {|WITH
    dc AS (SELECT
      COUNT(*) AS total,
      SUM(CASE WHEN status='processing' THEN 1 ELSE 0 END) AS processing,
      SUM(CASE WHEN status='done'       THEN 1 ELSE 0 END) AS done_,
      SUM(CASE WHEN status='failed'     THEN 1 ELSE 0 END) AS failed_,
      SUM(CASE WHEN status='removed'    THEN 1 ELSE 0 END) AS removed_
      FROM docs),
    tc AS (SELECT
      SUM(CASE WHEN status='pending' THEN 1 ELSE 0 END) AS pending,
      SUM(CASE WHEN status='running' THEN 1 ELSE 0 END) AS running,
      SUM(CASE WHEN status='done'    THEN 1 ELSE 0 END) AS done_,
      SUM(CASE WHEN status='failed'  THEN 1 ELSE 0 END) AS failed_
      FROM tasks),
    pc AS (SELECT COUNT(*) AS cnt FROM pois),
    dw AS (SELECT
      SUM(CASE WHEN status='queued'  THEN 1 ELSE 0 END) AS queued,
      SUM(CASE WHEN status='posted'  THEN 1 ELSE 0 END) AS posted,
      SUM(CASE WHEN status='flagged' THEN 1 ELSE 0 END) AS flagged
      FROM dweets),
    sc AS (SELECT COUNT(*) AS cnt FROM syntheses)
  SELECT
    dc.total,    dc.processing, dc.done_,   dc.failed_,
    tc.pending,  tc.running,    tc.done_,   tc.failed_,
    pc.cnt,
    dw.queued,   dw.posted,     dw.flagged,
    sc.cnt,
    dc.removed_
  FROM dc, tc, pc, dw, sc|} in
  let stmt   = Sqlite3.prepare store.db sql in
  let result =
    if Sqlite3.step stmt = Sqlite3.Rc.ROW then {
      doc_total      = Sqlite3.column_int stmt 0;
      doc_processing = Sqlite3.column_int stmt 1;
      doc_done       = Sqlite3.column_int stmt 2;
      doc_failed     = Sqlite3.column_int stmt 3;
      task_pending   = Sqlite3.column_int stmt 4;
      task_running   = Sqlite3.column_int stmt 5;
      task_done      = Sqlite3.column_int stmt 6;
      task_failed    = Sqlite3.column_int stmt 7;
      poi_count      = Sqlite3.column_int stmt 8;
      dweet_queued   = Sqlite3.column_int stmt 9;
      dweet_posted   = Sqlite3.column_int stmt 10;
      dweet_flagged  = Sqlite3.column_int stmt 11;
      synth_count    = Sqlite3.column_int stmt 12;
      doc_removed    = Sqlite3.column_int stmt 13;
      docs_by_source = [];
    } else empty_stats
  in
  Sqlite3.finalize stmt |> ignore;
  { result with docs_by_source = docs_by_source store }

type leaderboard_row = {
  lb_doc_id : int;
  lb_name   : string;
  lb_total  : int;
  lb_kinds  : (string * int) list;
}

let get_leaderboard store =
  let sql = {|
    WITH totals AS (
      SELECT doc_id, COUNT(*) AS total
      FROM tasks WHERE status = 'done'
      GROUP BY doc_id
    )
    SELECT d.id, d.file_name, t.kind, COUNT(t.id) AS cnt
    FROM docs d
    LEFT JOIN tasks  t  ON t.doc_id  = d.id AND t.status = 'done'
    LEFT JOIN totals tt ON tt.doc_id = d.id
    GROUP BY d.id, d.file_name, t.kind
    ORDER BY COALESCE(tt.total, 0) DESC, d.id, t.kind
  |} in
  let stmt = Sqlite3.prepare store.db sql in
  let raw  = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    raw := ( Sqlite3.column_int  stmt 0
           , Sqlite3.column_text stmt 1
           , Sqlite3.column_text stmt 2
           , Sqlite3.column_int  stmt 3 ) :: !raw
  done;
  Sqlite3.finalize stmt |> ignore;
  let cur_id    = ref (-1) in
  let cur_name  = ref "" in
  let cur_kinds = ref [] in
  let cur_total = ref 0 in
  let result    = ref [] in
  let flush () =
    if !cur_id >= 0 then
      result := { lb_doc_id = !cur_id; lb_name = !cur_name;
                  lb_total  = !cur_total;
                  lb_kinds  = List.rev !cur_kinds } :: !result
  in
  List.iter (fun (doc_id, name, kind, cnt) ->
    if doc_id <> !cur_id then begin
      flush ();
      cur_id := doc_id; cur_name := name;
      cur_kinds := []; cur_total := 0
    end;
    if kind <> "" then begin
      cur_kinds := (kind, cnt) :: !cur_kinds;
      cur_total := !cur_total + cnt
    end
  ) (List.rev !raw);
  flush ();
  List.rev !result

let get_pipeline_status store =
  (* MATERIALIZED: each CTE is computed once.  Without it SQLite re-scans
     active_kind for every doc row (2.1 s instead of 0.18 s on ~500 docs). *)
  let sql = {|
    WITH
      task_agg AS MATERIALIZED (
        SELECT
          doc_id,
          SUM(CASE WHEN status='pending' THEN 1 ELSE 0 END) AS pending,
          SUM(CASE WHEN status='running' THEN 1 ELSE 0 END) AS running,
          SUM(CASE WHEN status='done'    THEN 1 ELSE 0 END) AS done_count,
          SUM(CASE WHEN status='failed'  THEN 1 ELSE 0 END) AS failed,
          MAX(updated_at) AS updated_at,
          MIN(CASE WHEN status='failed' THEN error END) AS error
        FROM tasks GROUP BY doc_id
      ),
      active_kind AS MATERIALIZED (
        SELECT doc_id, kind FROM (
          SELECT doc_id, kind,
            ROW_NUMBER() OVER (
              PARTITION BY doc_id ORDER BY
                CASE status WHEN 'running' THEN 0 ELSE 1 END,
                @STAGE_CASE@, id
            ) AS rn
          FROM tasks WHERE status IN ('pending','running')
        ) WHERE rn = 1
      ),
      priority_agg AS MATERIALIZED (
        SELECT doc_id,
          MIN(@DISPLAY_CASE@) AS queue_priority
        FROM tasks WHERE status IN ('pending','running') GROUP BY doc_id
      ),
      pending_kinds AS MATERIALIZED (
        SELECT doc_id,
          '[' || GROUP_CONCAT(json_object('k', kind, 'n', cnt)) || ']' AS pending_kinds
        FROM (
          SELECT doc_id, kind, COUNT(*) AS cnt FROM tasks
          WHERE status IN ('pending','running') GROUP BY doc_id, kind
        ) GROUP BY doc_id
      ),
      poi_counts AS MATERIALIZED (
        SELECT doc_hash, COUNT(*) AS poi_count FROM pois GROUP BY doc_hash
      ),
      dweet_counts AS MATERIALIZED (
        SELECT doc_id, COUNT(*) AS dweet_count FROM dweets GROUP BY doc_id
      )
    SELECT
      d.id, d.file_name, d.status,
      COALESCE(ak.kind,  '') AS active_kind,
      COALESCE(ta.pending,    0),
      COALESCE(ta.running,    0),
      COALESCE(ta.done_count, 0),
      COALESCE(ta.failed,     0),
      COALESCE(pc.poi_count,    0),
      COALESCE(dc.dweet_count,  0),
      COALESCE(pa.queue_priority, 999),
      COALESCE(pk.pending_kinds, '[]'),
      COALESCE(ta.error, ''),
      COALESCE(ta.updated_at, d.created_at),
      d.source,
      d.boost
    FROM docs d
    LEFT JOIN task_agg     ta ON ta.doc_id    = d.id
    LEFT JOIN active_kind  ak ON ak.doc_id    = d.id
    LEFT JOIN priority_agg pa ON pa.doc_id    = d.id
    LEFT JOIN pending_kinds pk ON pk.doc_id   = d.id
    LEFT JOIN poi_counts    pc ON pc.doc_hash  = d.hash
    LEFT JOIN dweet_counts  dc ON dc.doc_id    = d.id
    ORDER BY
      CASE d.status WHEN 'processing' THEN 0 WHEN 'pending' THEN 1 WHEN 'done' THEN 2 ELSE 3 END,
      d.created_at DESC
  |} in
  (* priorities come from Task, the same ones the scheduler uses *)
  let sql = sql
    |> Str.global_replace (Str.regexp_string "@STAGE_CASE@")
         (Task.sql_case ~column:"kind" ~default:7 Task.stage_priority)
    |> Str.global_replace (Str.regexp_string "@DISPLAY_CASE@")
         (Task.sql_case ~column:"kind" ~default:2 Task.display_priority) in
  let stmt = Sqlite3.prepare store.db sql in
  let rows = ref [] in
  while Sqlite3.step stmt = Sqlite3.Rc.ROW do
    rows := {
      doc_id         = Sqlite3.column_int    stmt 0;
      file_name      = Sqlite3.column_text   stmt 1;
      doc_status     = Doc_status.of_string (Sqlite3.column_text stmt 2);
      active_kind    = Sqlite3.column_text   stmt 3;
      pending        = Sqlite3.column_int    stmt 4;
      running        = Sqlite3.column_int    stmt 5;
      done_count     = Sqlite3.column_int    stmt 6;
      failed         = Sqlite3.column_int    stmt 7;
      poi_count      = Sqlite3.column_int    stmt 8;
      dweet_count    = Sqlite3.column_int    stmt 9;
      queue_priority = Sqlite3.column_int    stmt 10;
      pending_kinds  = (let s = Sqlite3.column_text stmt 11 in
        (try Yojson.Basic.from_string s |> Yojson.Basic.Util.to_list
             |> List.filter_map (fun o ->
               let open Yojson.Basic.Util in
               try Some (o |> member "k" |> to_string, o |> member "n" |> to_int)
               with _ -> None)
         with _ -> []));
      error          = Sqlite3.column_text   stmt 12;
      updated_at     = Sqlite3.column_double stmt 13;
      source         = Sqlite3.column_text   stmt 14;
      boost          = Boost.of_int (Sqlite3.column_int stmt 15);
    } :: !rows
  done;
  Sqlite3.finalize stmt |> ignore;
  List.rev !rows
