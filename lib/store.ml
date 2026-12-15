open Types

type t = {
  db             : Sqlite3.db;
  mutable in_txn : bool;
}

(* Attempts a task gets in all (retries with backoff in between, see
   Pipeline.retry_delays) before it is moved to the dead-letter queue
   (status = 'failed').  Waiting for an LLM backend or for a doc's source
   file doesn't count as an attempt. *)
let max_task_attempts = 4

let schema = {|
  -- A workspace holds one body of work: its sources, its documents and all
  -- that is made from them.  Workspace 1, "Default", always exists.
  CREATE TABLE IF NOT EXISTS workspaces (
    id         INTEGER PRIMARY KEY AUTOINCREMENT,
    name       TEXT    NOT NULL UNIQUE COLLATE NOCASE,
    created_at REAL    NOT NULL,
    deleted_at REAL,                         -- deleted: purged once past the undo window
    legal_hold INTEGER NOT NULL DEFAULT 0,   -- 1: neither deleted nor purged
    visibility TEXT    NOT NULL DEFAULT 'private' CHECK (visibility IN ('private', 'internal', 'public')),
    weight     INTEGER NOT NULL DEFAULT 1 CHECK (weight BETWEEN 1 AND 100),  -- its share of the pipeline's turns
    paused     INTEGER NOT NULL DEFAULT 0,                                   -- 1: its tasks wait
    strategy   TEXT    NOT NULL DEFAULT 'spread' CHECK (strategy IN ('spread', 'random', 'synthesis')),
    delivery   TEXT    NOT NULL DEFAULT 'drip' CHECK (delivery IN ('drip', 'at_once')),
    mode       TEXT,                         -- its mode's JSON, fixed when started; NULL: in setup
    started_at REAL
  );
  INSERT OR IGNORE INTO workspaces (id, name, created_at) VALUES (1, 'Default', unixepoch());
  -- Text extracted from a file, by its content hash: shared by the
  -- documents of every workspace holding that file (OCR is done once).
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
    workspace_id    INTEGER NOT NULL DEFAULT 1 REFERENCES workspaces(id),
    hash            TEXT    NOT NULL,   -- content: one document per hash in a workspace
    status          TEXT    NOT NULL DEFAULT 'pending' CHECK (status IN (@DOC_STATUSES@)),
    source          TEXT    NOT NULL DEFAULT '',  -- name of the source its location is in
    pass_count      INTEGER NOT NULL DEFAULT 0,
    pass_started_at REAL    NOT NULL DEFAULT 0,
    needs_recompile INTEGER NOT NULL DEFAULT 0,
    lang            TEXT    NOT NULL DEFAULT 'en',
    boost           INTEGER NOT NULL DEFAULT 0,
    removed_at      REAL,                         -- when it was removed; NULL unless removed
    created_at      REAL    NOT NULL,
    lab             INTEGER NOT NULL DEFAULT 0,   -- 1: a test file of the workspace's lab, never its own
    UNIQUE (workspace_id, hash)
  );
  -- A workspace's own documents: everything that lists, counts or watches
  -- documents reads this, so a lab's test files are left out in one place.
  CREATE VIEW IF NOT EXISTS workspace_docs AS SELECT * FROM docs WHERE lab = 0;
  CREATE TABLE IF NOT EXISTS pois (
    id             INTEGER PRIMARY KEY AUTOINCREMENT,
    doc_id         INTEGER NOT NULL,
    chunk_idx      INTEGER NOT NULL DEFAULT -1,
    fact           TEXT    NOT NULL,
    fields         TEXT    NOT NULL DEFAULT '{}',   -- its mode's fields, by name (Field)
    quote          TEXT,                            -- the words it rests on, found in the text (Cite)
    page           INTEGER,                         -- the page they are on; NULL: unknown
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
    workspace_id INTEGER NOT NULL DEFAULT 1,   -- its source's
    source       TEXT NOT NULL,
    entry_id     TEXT NOT NULL,
    name         TEXT NOT NULL,
    fingerprint  TEXT NOT NULL,
    hash         TEXT NOT NULL,
    path         TEXT NOT NULL,   -- local file (a source's own file, or its cached copy)
    PRIMARY KEY (workspace_id, source, entry_id)
  );
  CREATE INDEX IF NOT EXISTS source_entries_hash ON source_entries(workspace_id, hash);
  -- Instance settings set from the web UI (the admin password hash).
  CREATE TABLE IF NOT EXISTS settings (
    key   TEXT PRIMARY KEY,
    value TEXT NOT NULL
  );
  -- Accounts.  password_hash: "pbkdf2-sha256$<iterations>$<salt>$<hash>".
  CREATE TABLE IF NOT EXISTS users (
    id            INTEGER PRIMARY KEY AUTOINCREMENT,
    name          TEXT    NOT NULL UNIQUE COLLATE NOCASE,
    role          TEXT    NOT NULL CHECK (role IN ('owner', 'user')),
    password_hash TEXT    NOT NULL,
    created_at    REAL    NOT NULL,
    permissions   TEXT    NOT NULL DEFAULT ''   -- a user's (Permission), comma-separated
  );
  -- What a user may do in a workspace (an owner may do anything anywhere).
  CREATE TABLE IF NOT EXISTS memberships (
    workspace_id INTEGER NOT NULL,
    user_id      INTEGER NOT NULL,
    access       TEXT    NOT NULL CHECK (access IN ('manager', 'editor', 'reader')),
    PRIMARY KEY (workspace_id, user_id)
  );
  -- One-time links to create an account (and, optionally, its membership of
  -- a workspace); only the token's SHA-256 is kept.
  CREATE TABLE IF NOT EXISTS invites (
    id           INTEGER PRIMARY KEY AUTOINCREMENT,
    token_hash   TEXT    NOT NULL UNIQUE,
    role         TEXT    NOT NULL CHECK (role IN ('account_manager', 'user')),
    workspace_id INTEGER,
    access       TEXT    CHECK (access IN ('manager', 'editor', 'reader')),
    created_at   REAL    NOT NULL,
    expires_at   REAL    NOT NULL
  );
  -- Who did what, when, where, and how it went.  Append-only (the triggers
  -- refuse changes, and deletes before a year); it outlives its workspace,
  -- so the workspace's name is kept with each entry.
  CREATE TABLE IF NOT EXISTS audit (
    id             INTEGER PRIMARY KEY AUTOINCREMENT,
    at             REAL    NOT NULL,
    actor          TEXT    NOT NULL,              -- account name, "bot <token id>", or "" (not signed in)
    actor_id       INTEGER,                       -- the account
    workspace_id   INTEGER,                       -- NULL: the instance
    workspace_name TEXT,
    action         TEXT    NOT NULL,              -- "POST /api/...", "sign in", ...
    target         TEXT    NOT NULL DEFAULT '',   -- what it was about
    outcome        TEXT    NOT NULL CHECK (outcome IN ('ok', 'refused', 'failed')),
    detail         TEXT    NOT NULL DEFAULT ''    -- why, when not ok
  );
  CREATE INDEX IF NOT EXISTS audit_by_workspace ON audit (workspace_id, id);
  CREATE TRIGGER IF NOT EXISTS audit_append_only BEFORE UPDATE ON audit
    BEGIN SELECT RAISE(ABORT, 'the audit log is append-only'); END;
  CREATE TRIGGER IF NOT EXISTS audit_kept_a_year BEFORE DELETE ON audit
    WHEN old.at > unixepoch() - 365 * 86400
    BEGIN SELECT RAISE(ABORT, 'audit entries are kept a year'); END;
  -- Sources added from the admin UI (feeds), watched besides the
  -- configured ones.
  CREATE TABLE IF NOT EXISTS sources (
    workspace_id INTEGER NOT NULL DEFAULT 1,
    name         TEXT NOT NULL,   -- e.g. rss:https://example.org/feed
    spec         TEXT NOT NULL,   -- what Source.of_spec parses
    added_at     REAL NOT NULL,
    PRIMARY KEY (workspace_id, name)
  );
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
  -- Every point's field values that can be grouped or sorted (Field.index):
  -- a date, an entity's name, a choice, an amount's currency and sum...
  -- so code that knows nothing of a mode can find points by them.
  CREATE TABLE IF NOT EXISTS poi_values (
    poi_id INTEGER NOT NULL,
    field  TEXT    NOT NULL,
    key    TEXT    NOT NULL,
    num    REAL
  );
  CREATE INDEX IF NOT EXISTS poi_values_key ON poi_values (field, key);
  CREATE INDEX IF NOT EXISTS poi_values_poi ON poi_values (poi_id);
  -- A point's vector for an embedding model (Meaning): float32, unit length.
  -- One per model, so changing the model keeps the old ones until the points go.
  CREATE TABLE IF NOT EXISTS poi_vectors (
    poi_id INTEGER NOT NULL,
    model  TEXT    NOT NULL,
    dim    INTEGER NOT NULL,
    vec    BLOB    NOT NULL,
    PRIMARY KEY (poi_id, model)
  );
  -- The lab: a workspace in setup tries a mode on some of its documents.
  -- A trial's output stays in these tables, never reaching the feed, and
  -- goes when the workspace starts (Lab).  A lab draft is the mode being
  -- worked on, one per workspace.
  CREATE TABLE IF NOT EXISTS lab_drafts (
    workspace_id INTEGER PRIMARY KEY,
    mode         TEXT NOT NULL,   -- a mode's JSON
    updated_at   REAL NOT NULL,
    updated_by   TEXT NOT NULL DEFAULT ''
  );
  CREATE TABLE IF NOT EXISTS trials (
    id           INTEGER PRIMARY KEY AUTOINCREMENT,
    workspace_id INTEGER NOT NULL,
    mode         TEXT    NOT NULL,   -- the mode tried, as it was
    docs         TEXT    NOT NULL,   -- JSON: the doc ids tried
    chunks       INTEGER NOT NULL,   -- per doc; 0: all of it
    created_at   REAL    NOT NULL,
    created_by   TEXT    NOT NULL DEFAULT ''
  );
  CREATE TABLE IF NOT EXISTS trial_points (
    id         INTEGER PRIMARY KEY AUTOINCREMENT,
    trial_id   INTEGER NOT NULL,
    doc_id     INTEGER NOT NULL,
    chunk_idx  INTEGER NOT NULL,
    fact       TEXT    NOT NULL,
    tags       TEXT    NOT NULL,
    fields     TEXT    NOT NULL DEFAULT '{}',
    created_at REAL    NOT NULL,
    quote      TEXT,
    page       INTEGER
  );
  CREATE INDEX IF NOT EXISTS trial_points_trial ON trial_points (trial_id);
  CREATE TABLE IF NOT EXISTS trial_posts (
    id         INTEGER PRIMARY KEY AUTOINCREMENT,
    trial_id   INTEGER NOT NULL,
    point_id   INTEGER NOT NULL UNIQUE,
    content    TEXT    NOT NULL,
    tags       TEXT    NOT NULL,
    diagram    TEXT,
    created_at REAL    NOT NULL
  );
  -- A trial's syntheses: a trial point and the points it was written from.
  CREATE TABLE IF NOT EXISTS trial_syntheses (
    id         INTEGER PRIMARY KEY AUTOINCREMENT,
    trial_id   INTEGER NOT NULL,
    point_id   INTEGER NOT NULL UNIQUE,   -- the seed
    sources    TEXT    NOT NULL,          -- JSON: the trial points, the seed first
    content    TEXT    NOT NULL,
    tags       TEXT    NOT NULL,
    diagram    TEXT,
    created_at REAL    NOT NULL
  );
  -- Modes saved in this instance (the built-in ones are dwitter's own):
  -- each a mode's JSON document (Mode).
  CREATE TABLE IF NOT EXISTS modes (
    id       TEXT PRIMARY KEY,
    doc      TEXT NOT NULL,
    saved_at REAL NOT NULL,
    saved_by TEXT NOT NULL DEFAULT ''
  );
  CREATE TABLE IF NOT EXISTS feed_tags (
    item_type TEXT    NOT NULL,
    item_id   INTEGER NOT NULL,
    tag       TEXT    NOT NULL
  );
  CREATE UNIQUE INDEX IF NOT EXISTS dweets_poi_id ON dweets(poi_id) WHERE poi_id IS NOT NULL;
  CREATE INDEX IF NOT EXISTS tasks_pending        ON tasks(status, id);
  CREATE INDEX IF NOT EXISTS pois_chunk           ON pois(doc_id, chunk_idx);
  CREATE INDEX IF NOT EXISTS pois_synthesized     ON pois(doc_id, synthesized_at);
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


(* --- Statements ---
   Every query goes through [exec] / [query] / [query_one]: values are bound
   with their types, a step that fails raises — a write that fails (busy
   past the timeout, a constraint, a full disk) must not go unnoticed — and
   the statement is finalized even when reading a row raises. *)

type value = Int of int | Text of string | Float of float | Blob of string | Null

let text_opt = function Some s -> Text s | None -> Null
let int_opt = function Some n -> Int n | None -> Null
let bool_value b = Int (if b then 1 else 0)
let ws (WorkspaceId w) = Int w

let fail store sql rc =
  let message = Sqlite3.errmsg store.db in
  failwith (Printf.sprintf "SQLite %s: %s, in: %s" (Sqlite3.Rc.to_string rc) message (Util.clip 160 (String.trim sql)))

let with_stmt store sql args f =
  let stmt = Sqlite3.prepare store.db sql in
  let bind i value =
    let position = i + 1 in
    let rc =
      match value with
      | Int n -> Sqlite3.bind_int stmt position n
      | Text s -> Sqlite3.bind_text stmt position s
      | Float f -> Sqlite3.bind_double stmt position f
      | Blob b -> Sqlite3.bind_blob stmt position b
      | Null -> Sqlite3.bind stmt position Sqlite3.Data.NULL
    in
    if rc <> Sqlite3.Rc.OK then fail store sql rc
  in
  let run () =
    List.iteri bind args;
    f stmt
  in
  Fun.protect ~finally:(fun () -> ignore (Sqlite3.finalize stmt)) run

(* Run [sql] to completion; rows it returns are ignored. *)
let exec ?(args = []) store sql =
  let rec to_the_end stmt =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.DONE -> ()
    | Sqlite3.Rc.ROW -> to_the_end stmt
    | rc -> fail store sql rc
  in
  with_stmt store sql args to_the_end

(* Rows changed by the last [exec]. *)
let changes store = Sqlite3.changes store.db

let last_id store = Int64.to_int (Sqlite3.last_insert_rowid store.db)

(* Every row, read by [row]. *)
let query ?(args = []) store sql row =
  let rec rows stmt found =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> rows stmt (row stmt :: found)
    | Sqlite3.Rc.DONE -> List.rev found
    | rc -> fail store sql rc
  in
  with_stmt store sql args (fun stmt -> rows stmt [])

(* The first row, if any. *)
let query_one ?(args = []) store sql row =
  let first stmt =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> Some (row stmt)
    | Sqlite3.Rc.DONE -> None
    | rc -> fail store sql rc
  in
  with_stmt store sql args first

(* The first column of the first row, as an int (0 when there is none). *)
let count ?args store sql =
  query_one ?args store sql (fun s -> Sqlite3.column_int s 0)
  |> Option.value ~default:0

let exists ?args store sql = query_one ?args store sql ignore <> None

(* A number that changes whenever another connection commits to the
   database: unchanged, nothing anyone else reads has changed. *)
let data_version store =
  Option.value ~default:0 (query_one store "PRAGMA data_version" (fun s -> Sqlite3.column_int s 0))


let int_col s i = Sqlite3.column_int s i
let text_col s i = Sqlite3.column_text s i
let float_col s i = Sqlite3.column_double s i
let bool_col s i = int_col s i = 1

(* NULL: None *)
let int_opt_col s i =
  match Sqlite3.column s i with
  | Sqlite3.Data.INT n -> Some (Int64.to_int n)
  | _ -> None

let float_opt_col s i =
  match Sqlite3.column s i with
  | Sqlite3.Data.FLOAT f -> Some f
  | _ -> None

let text_opt_col s i =
  match Sqlite3.column s i with
  | Sqlite3.Data.TEXT t -> Some t
  | _ -> None

(* --- Opening --- *)

let exec_exn db sql =
  match Sqlite3.exec db sql with
  | Sqlite3.Rc.OK -> ()
  | rc -> failwith (Printf.sprintf "SQLite %s failed: %s (%s)" sql (Sqlite3.Rc.to_string rc) (Sqlite3.errmsg db))

let open_db path =
  let db = Sqlite3.db_open path in
  (* First, before anything writes the file: a new database is created in
     incremental auto-vacuum mode, so the GC sweep can give free pages back
     to the disk a little at a time ([reclaim_free_space]).  On an existing
     one it only takes effect at the next VACUUM. *)
  exec_exn db "PRAGMA auto_vacuum=INCREMENTAL";
  exec_exn db "PRAGMA journal_mode=WAL";
  exec_exn db "PRAGMA synchronous=NORMAL";
  exec_exn db "PRAGMA busy_timeout=5000";
  exec_exn db "PRAGMA cache_size=-8000";
  let store = { db; in_txn = false } in
  if count store "PRAGMA user_version" = 0 then begin
    if Sqlite3.exec db schema <> Sqlite3.Rc.OK then
      failwith (Printf.sprintf "Schema init failed: %s" (Sqlite3.errmsg db));
    exec_exn db "PRAGMA user_version=1"
  end;
  store

(* A store connection is shared by several Eio fibers.  SQLite transactions are
   per-connection, so the body [f] MUST NOT yield (no Eio.Fiber.yield, no I/O,
   no mutex/stream waits): if it did, another fiber's statements would run
   inside this transaction and a ROLLBACK would silently discard them.
   Keep bodies to plain store calls. *)
let with_transaction store f =
  let rollback () =
    (try exec_exn store.db "ROLLBACK" with _ -> ());
    store.in_txn <- false
  in
  let commit result =
    match exec_exn store.db "COMMIT" with
    | () ->
        store.in_txn <- false;
        result
    | exception e ->
        rollback ();
        raise e
  in
  if store.in_txn then failwith "Store.with_transaction: nested transaction on shared connection";
  exec_exn store.db "BEGIN";
  store.in_txn <- true;
  match f () with
  | exception e ->
      rollback ();
      raise e
  | result -> commit result

(* A list of ids (points, docs) as JSON, and back. *)
let pois_to_json ids = Yojson.Basic.to_string (`List (List.map (fun i -> `Int i) ids))

let pois_of_json s =
  try
    Yojson.Basic.from_string s
    |> Yojson.Basic.Util.to_list
    |> List.map Yojson.Basic.Util.to_int
  with _ -> []

let tags_to_json tags = Yojson.Basic.to_string (`List (List.map (fun s -> `String s) tags))

let tags_of_json s =
  try
    Yojson.Basic.from_string s
    |> Yojson.Basic.Util.to_list
    |> List.map Yojson.Basic.Util.to_string
  with _ -> []

let col_diagram stmt n =
  match Sqlite3.column stmt n with
  | Sqlite3.Data.TEXT s when s <> "" -> Some s
  | _ -> None

let doc_of_cols stmt i =
  { file_name = text_col stmt i
  ; file_path = text_col stmt (i + 1)
  ; hash      = DocHash (text_col stmt (i + 2))
  }

(* --- Docs --- *)

(* A doc is its content within a workspace: inserting a (workspace, hash)
   that already exists is a no-op.  Everything else addresses a doc by id.
   Name/path changes go through [set_doc_location]. *)
let insert_doc store ~workspace ~source (doc : doc) =
  let (DocHash hash) = doc.hash in
  exec store
    "INSERT OR IGNORE INTO docs (workspace_id, file_name, file_path, hash, source, created_at) VALUES (?,?,?,?,?,?)"
    ~args:
      [ ws workspace
      ; Text doc.file_name
      ; Text doc.file_path
      ; Text hash
      ; Text source
      ; Float (Unix.gettimeofday ())
      ]

(* Point a doc at a new name/path (the source was renamed/moved).
   dweets/syntheses reference docs by id, so they follow automatically. *)
let set_doc_location store doc_id ~source ~file_name ~file_path =
  exec store "UPDATE docs SET file_name = ?, file_path = ?, source = ? WHERE id = ?"
    ~args:[Text file_name; Text file_path; Text source; Int doc_id]

let get_doc_id store ~workspace (DocHash h) =
  query_one store "SELECT id FROM docs WHERE workspace_id = ? AND hash = ?" ~args:[ws workspace; Text h]
    (fun s -> int_col s 0)

let get_doc_by_id store doc_id =
  query_one store "SELECT file_name, file_path, hash FROM docs WHERE id = ? LIMIT 1"
    ~args:[Int doc_id] (fun s -> doc_of_cols s 0)

let update_doc_status store doc_id (status : Doc_status.t) =
  exec store "UPDATE docs SET status = ? WHERE id = ?"
    ~args:[Text (Doc_status.to_string status); Int doc_id]

let get_pass_count store doc_id =
  count store "SELECT pass_count FROM docs WHERE id = ?" ~args:[Int doc_id]

let increment_pass_count store doc_id =
  exec store "UPDATE docs SET pass_count = pass_count + 1 WHERE id = ?" ~args:[Int doc_id]

(* Mark the start of a compile pass; POIs created after this count as "new". *)
let start_pass store doc_id =
  exec store "UPDATE docs SET pass_started_at = ? WHERE id = ?"
    ~args:[Float (Unix.gettimeofday ()); Int doc_id]

(* POIs inserted (not merged) since the current pass started. *)
let new_pois_this_pass store doc_id =
  count store {|SELECT COUNT(*) FROM pois p JOIN docs d ON d.id = p.doc_id
                WHERE d.id = ? AND p.created_at >= d.pass_started_at|} ~args:[Int doc_id]

(* --- Tasks --- *)

let insert_task store ~doc_id ~(kind : Task.kind) =
  let now = Unix.gettimeofday () in
  exec store
    {|INSERT INTO tasks (doc_id, kind, payload, status, created_at, updated_at)
      VALUES (?,?,?,'pending',?,?)|}
    ~args:
      [ Int doc_id
      ; Text (Task.kind_name kind)
      ; Text (Task.payload_of_kind kind)
      ; Float now
      ; Float now
      ];
  last_id store

(* Insert many tasks for one doc atomically. Returns ids in input order. The
   transaction body is pure SQLite — it cannot yield to other fibers. *)
let insert_tasks store ~doc_id (kinds : Task.kind list) =
  let insert_all () = List.map (fun kind -> insert_task store ~doc_id ~kind) kinds in
  if kinds = [] then [] else with_transaction store insert_all

let set_task_status store id status =
  exec store "UPDATE tasks SET status = ?, updated_at = ? WHERE id = ?"
    ~args:[Text (Task.Status.to_string status); Float (Unix.gettimeofday ()); Int id]

let mark_task_running store id = set_task_status store id Task.Status.Running
let mark_task_done store id = set_task_status store id Task.Status.Done

(* Record a task failure.  Bumps the attempt counter; while attempts remain the
   task goes back to 'pending' (caller re-queues it after a backoff), otherwise
   it is parked in the dead-letter queue as 'failed'.
   Returns [`Retry attempts] or [`Dead]. *)
let record_task_failure store id message =
  let outcome =
    query_one store
      {|UPDATE tasks
        SET attempts   = attempts + 1,
            status     = CASE WHEN attempts + 1 < ? THEN 'pending' ELSE 'failed' END,
            error      = ?,
            updated_at = ?
        WHERE id = ?
        RETURNING attempts, status|}
      ~args:[ Int max_task_attempts; Text message; Float (Unix.gettimeofday ()); Int id ]
      (fun s -> (int_col s 0, text_col s 1))
  in
  match outcome with
  | Some (attempts, status) when status = Task.Status.(to_string Pending) -> `Retry attempts
  | _ -> `Dead

let reset_running_tasks store =
  exec store "UPDATE tasks SET status='pending', updated_at=unixepoch() WHERE status='running'"

let count_kind_tasks store doc_id kind_name =
  count store "SELECT COUNT(*) FROM tasks WHERE doc_id = ? AND kind = ?"
    ~args:[Int doc_id; Text kind_name]

(* One past the highest chunk index queued for the doc, in any pass. *)
let next_chunk_idx store doc_id =
  count store
    {|SELECT COALESCE(MAX(CAST(json_extract(payload, '$.chunk_idx') AS INTEGER)), -1) + 1
      FROM tasks WHERE doc_id = ? AND kind = ?|}
    ~args:[Int doc_id; Text Task.Name.compile_chunk]

let any_task_exists store doc_id =
  exists store "SELECT 1 FROM tasks WHERE doc_id = ? LIMIT 1" ~args:[Int doc_id]

(* A doc's own work: every task but a trial's, which never decides the
   doc's state (Task.is_trial). *)
let doc_work = Printf.sprintf "kind NOT IN (%s)" Task.Name.trial_list

let failed_task_count store doc_id =
  count store ("SELECT COUNT(*) FROM tasks WHERE doc_id = ? AND status = 'failed' AND " ^ doc_work)
    ~args:[Int doc_id]

let pending_task_count store doc_id =
  count store ("SELECT COUNT(*) FROM tasks WHERE doc_id = ? AND status IN ('pending','running') AND " ^ doc_work)
    ~args:[Int doc_id]

(* Stored tasks matching [where], with their docs, as queue entries.  A row
   whose kind or payload no longer parses is reported and skipped. *)
let load_tasks ?args store ~where =
  let sql =
    Printf.sprintf
      {|SELECT t.id, t.doc_id, t.kind, t.payload, d.file_name, d.file_path, d.hash
        FROM tasks t JOIN docs d ON d.id = t.doc_id
        WHERE %s
        ORDER BY t.id|}
      where
  in
  let task s =
    let id = int_col s 0 in
    let name = text_col s 2 in
    match Task.kind_of_name_payload name (text_col s 3) with
    | Some kind -> Some { Task.id; doc = doc_of_cols s 4; doc_id = int_col s 1; kind }
    | None ->
        Printf.eprintf "  task %d: unknown kind or payload '%s', skipped\n%!" id name;
        None
  in
  query ?args store sql task
  |> List.filter_map Fun.id

let load_pending_tasks store = load_tasks store ~where:"t.status = 'pending'"

(* Move dead-lettered tasks back to 'pending' with a fresh attempt budget,
   and their docs to 'processing'.  [doc_id = None] requeues every failed
   task.  Returns the requeued tasks, for the in-memory queue. *)
let requeue_failed store ~doc_id =
  let where = "t.status = 'failed' AND d.status <> 'removed'" in
  let failed () =
    match doc_id with
    | None -> load_tasks store ~where
    | Some d -> load_tasks store ~where:(where ^ " AND t.doc_id = ?") ~args:[ Int d ]
  in
  let requeue () =
    let tasks = failed () in
    let now = Unix.gettimeofday () in
    let fresh (t : Task.t) =
      exec store "UPDATE tasks SET status='pending', attempts=0, error='', updated_at=? WHERE id=?"
        ~args:[ Float now; Int t.id ]
    in
    let processing doc_id = exec store "UPDATE docs SET status = 'processing' WHERE id = ?" ~args:[ Int doc_id ] in
    List.iter fresh tasks;
    tasks
    |> List.map (fun (t : Task.t) -> t.doc_id)
    |> List.sort_uniq compare
    |> List.iter processing;
    tasks
  in
  with_transaction store requeue

(* Extracted texts of [hashes] (a query) that no doc holds any more: a text
   is shared by every workspace holding the file. *)
let delete_unused_texts store hashes =
  exec store (Printf.sprintf
    "DELETE FROM doc_texts WHERE doc_hash IN (%s) AND doc_hash NOT IN (SELECT hash FROM docs)" hashes)

(* --- Workspaces --- *)

(* (id, name) of the workspaces not deleted, Default first. *)
let workspaces store =
  query store "SELECT id, name FROM workspaces WHERE deleted_at IS NULL ORDER BY id"
    (fun s -> (WorkspaceId (int_col s 0), text_col s 1))

type workspace = {
  ws_id         : workspace_id;
  ws_name       : string;
  ws_deleted_at : float option;
  ws_legal_hold : bool;
  ws_visibility : Visibility.t;
  ws_weight     : int;
  ws_paused     : bool;
  ws_strategy   : strategy;
  ws_delivery   : delivery;
}

let workspace_cols =
  "w.id, w.name, w.deleted_at, w.legal_hold, w.visibility, w.weight, w.paused, w.strategy, w.delivery"

let workspace_row s =
  let parsed parse default i = Option.value ~default (parse (text_col s i)) in
  { ws_id         = WorkspaceId (int_col s 0)
  ; ws_name       = text_col s 1
  ; ws_deleted_at = float_opt_col s 2
  ; ws_legal_hold = bool_col s 3
  ; ws_visibility = parsed Visibility.of_string Visibility.Private 4
  ; ws_weight     = int_col s 5
  ; ws_paused     = bool_col s 6
  ; ws_strategy   = parsed strategy_of_string Spread 7
  ; ws_delivery   = parsed delivery_of_string Drip 8
  }

(* -> the new workspace's id; None if the name is taken (any case). *)
let add_workspace store ~name =
  if exists store "SELECT 1 FROM workspaces WHERE name = ?" ~args:[ Text name ] then None
  else begin
    exec store "INSERT INTO workspaces (name, created_at) VALUES (?, ?)"
      ~args:[ Text name; Float (Unix.gettimeofday ()) ];
    Some (WorkspaceId (last_id store))
  end

(* Every workspace, deleted ones too, with its number of docs not removed. *)
let all_workspaces store =
  let sql =
    "SELECT " ^ workspace_cols ^ {|,
       (SELECT COUNT(*) FROM workspace_docs d WHERE d.workspace_id = w.id AND d.status <> 'removed')
     FROM workspaces w ORDER BY w.id|}
  in
  query store sql (fun s -> (workspace_row s, int_col s 9))

(* The workspaces not deleted. *)
let live_workspaces store =
  let sql = "SELECT " ^ workspace_cols ^ " FROM workspaces w WHERE w.deleted_at IS NULL ORDER BY w.id" in
  query store sql workspace_row

let get_workspace store w =
  let sql = "SELECT " ^ workspace_cols ^ " FROM workspaces w WHERE w.id = ?" in
  query_one store sql ~args:[ ws w ] workspace_row

(* One of a workspace's settings. *)
let set_workspace_column store w column value =
  exec store (Printf.sprintf "UPDATE workspaces SET %s = ? WHERE id = ?" column) ~args:[ value; ws w ]

let set_visibility store w v = set_workspace_column store w "visibility" (Text (Visibility.to_string v))
let set_weight store w n = set_workspace_column store w "weight" (Int n)
let set_paused store w on = set_workspace_column store w "paused" (bool_value on)
let set_strategy store w st = set_workspace_column store w "strategy" (Text (strategy_name st))
let set_delivery store w d = set_workspace_column store w "delivery" (Text (delivery_name d))
let set_legal_hold store w on = set_workspace_column store w "legal_hold" (bool_value on)

let set_workspace_deleted store w at =
  let value =
    match at with
    | Some t -> Float t
    | None -> Null
  in
  set_workspace_column store w "deleted_at" value

(* The workspace a doc is in. *)
let doc_workspace store doc_id =
  query_one store "SELECT workspace_id FROM docs WHERE id = ?" ~args:[ Int doc_id ]
    (fun s -> WorkspaceId (int_col s 0))

(* Deleted before [before], and not held. *)
let workspaces_to_purge store ~before =
  query store "SELECT id FROM workspaces WHERE deleted_at < ? AND legal_hold = 0"
    ~args:[Float before] (fun s -> WorkspaceId (int_col s 0))

(* A workspace and everything it owned, in one go: its docs and all made
   from them (tasks, points, posts, syntheses, page texts, tags), its source
   entries and added sources; extracted texts no other doc holds.  Files
   (its inbox) are the caller's. *)
let purge_workspace store w =
  with_transaction store (fun () ->
    exec store "CREATE TEMP TABLE IF NOT EXISTS purge (id INTEGER PRIMARY KEY, hash TEXT)";
    exec store "DELETE FROM purge";
    exec store "INSERT INTO purge SELECT id, hash FROM docs WHERE workspace_id = ?" ~args:[ws w];
    let synths = {|SELECT DISTINCT s.id FROM syntheses s, json_each(s.source_doc_ids) j
                   WHERE j.value IN (SELECT id FROM purge)|} in
    exec store (Printf.sprintf "DELETE FROM feed_tags WHERE item_type = 'synthesis' AND item_id IN (%s)" synths);
    exec store (Printf.sprintf "DELETE FROM syntheses WHERE id IN (%s)" synths);
    exec store {|DELETE FROM feed_tags WHERE item_type = 'dweet'
                 AND item_id IN (SELECT id FROM dweets WHERE doc_id IN (SELECT id FROM purge))|};
    exec store "DELETE FROM poi_values WHERE poi_id IN (SELECT id FROM pois WHERE doc_id IN (SELECT id FROM purge))";
    exec store "DELETE FROM poi_vectors WHERE poi_id IN (SELECT id FROM pois WHERE doc_id IN (SELECT id FROM purge))";
    List.iter (fun table ->
      exec store (Printf.sprintf "DELETE FROM %s WHERE doc_id IN (SELECT id FROM purge)" table))
      ["dweets"; "pois"; "tasks"; "doc_pages"];
    exec store "DELETE FROM docs WHERE id IN (SELECT id FROM purge)";
    delete_unused_texts store "SELECT hash FROM purge";
    List.iter (fun table ->
      exec store (Printf.sprintf "DELETE FROM %s WHERE workspace_id = ?" table) ~args:[ws w])
      ["source_entries"; "sources"; "memberships"; "invites"; "lab_drafts"];
    (* its lab: trials, all they made, their tasks *)
    exec store
      (Printf.sprintf
         {|DELETE FROM tasks WHERE kind IN (%s)
             AND CAST(json_extract(payload, '$.trial_id') AS INTEGER) IN (SELECT id FROM trials WHERE workspace_id = ?)|}
         Task.Name.trial_list)
      ~args:[ws w];
    List.iter (fun table ->
      exec store (Printf.sprintf "DELETE FROM %s WHERE trial_id IN (SELECT id FROM trials WHERE workspace_id = ?)" table)
        ~args:[ws w])
      ["trial_syntheses"; "trial_posts"; "trial_points"];
    exec store "DELETE FROM trials WHERE workspace_id = ?" ~args:[ws w];
    exec store "DELETE FROM workspaces WHERE id = ?" ~args:[ws w])

(* --- Modes ---
   Only storage: what a mode is, and the built-in ones, are Mode's. *)

(* The documents of the modes saved in this instance, by id. *)
let saved_modes store =
  query store "SELECT doc FROM modes ORDER BY id" (fun s -> text_col s 0)

(* A saved mode's id -> (who saved it, when). *)
let mode_savers store =
  query store "SELECT id, saved_by, saved_at FROM modes" (fun s -> (text_col s 0, (text_col s 1, float_col s 2)))

let save_mode store ~id ~by doc =
  exec store
    {|INSERT INTO modes (id, doc, saved_at, saved_by) VALUES (?,?,?,?)
      ON CONFLICT (id) DO UPDATE SET doc = excluded.doc, saved_at = excluded.saved_at, saved_by = excluded.saved_by|}
    ~args:[ Text id; Text doc; Float (Unix.gettimeofday ()); Text by ]

let delete_mode store id = exec store "DELETE FROM modes WHERE id = ?" ~args:[ Text id ]

(* A workspace's mode document; None: in setup. *)
let workspace_mode store w =
  query_one store "SELECT mode FROM workspaces WHERE id = ?" ~args:[ ws w ] (fun s -> text_opt_col s 0)
  |> Option.join

let set_workspace_mode store w doc =
  exec store "UPDATE workspaces SET mode = ?, started_at = ? WHERE id = ? AND mode IS NULL"
    ~args:[ Text doc; Float (Unix.gettimeofday ()); ws w ]

(* --- Users and invites ---
   Only storage: the rules (names, passwords, keeping an admin) are Auth's. *)

type user = {
  user_id          : int;
  user_name        : string;
  user_role        : Role.t;
  user_permissions : Permission.t list;
  user_created     : float;
}

let role_col s i = Option.value ~default:Role.User (Role.of_string (text_col s i))
let access_col s i = Option.value ~default:Access.Reader (Access.of_string (text_col s i))

let user_cols = "id, name, role, created_at, permissions"
let user_of s =
  { user_id          = int_col s 0
  ; user_name        = text_col s 1
  ; user_role        = role_col s 2
  ; user_created     = float_col s 3
  ; user_permissions = Permission.list_of_string (text_col s 4)
  }

let list_users store =
  query store ("SELECT " ^ user_cols ^ " FROM users ORDER BY name COLLATE NOCASE") user_of
let count_users store = count store "SELECT COUNT(*) FROM users"
let get_user store id =
  query_one store ("SELECT " ^ user_cols ^ " FROM users WHERE id = ?") ~args:[Int id] user_of

(* A user and their password hash, by name (any case). *)
let user_login store name =
  query_one store ("SELECT " ^ user_cols ^ ", password_hash FROM users WHERE name = ?")
    ~args:[Text name] (fun s -> (user_of s, text_col s 5))

let user_password_hash store id =
  query_one store "SELECT password_hash FROM users WHERE id = ?" ~args:[Int id] (fun s -> text_col s 0)

(* -> the new user's id; None if the name is taken *)
let add_user store ~name ~role ~password_hash =
  if exists store "SELECT 1 FROM users WHERE name = ?" ~args:[Text name] then None
  else begin
    exec store "INSERT INTO users (name, role, password_hash, created_at) VALUES (?, ?, ?, ?)"
      ~args:[Text name; Text (Role.to_string role); Text password_hash; Float (Unix.gettimeofday ())];
    Some (last_id store)
  end

let set_user_permissions store id permissions =
  exec store "UPDATE users SET permissions = ? WHERE id = ?" ~args:[Text (Permission.list_to_string permissions); Int id]
let set_user_password store id password_hash =
  exec store "UPDATE users SET password_hash = ? WHERE id = ?" ~args:[Text password_hash; Int id]
let delete_user store id =
  with_transaction store (fun () ->
    exec store "DELETE FROM memberships WHERE user_id = ?" ~args:[Int id];
    exec store "DELETE FROM users WHERE id = ?" ~args:[Int id])

(* --- Audit log --- *)

type audit_entry = {
  au_id        : int;
  au_at        : float;
  au_actor     : string;
  au_actor_id  : int option;
  au_workspace : (workspace_id * string) option;   (* None: the instance *)
  au_action    : string;
  au_target    : string;
  au_outcome   : string;   (* ok, refused, failed *)
  au_detail    : string;
}

let add_audit store (e : audit_entry) =
  let workspace_id, workspace_name =
    match e.au_workspace with
    | Some (w, name) -> (ws w, Text name)
    | None -> (Null, Null)
  in
  exec store
    {|INSERT INTO audit (at, actor, actor_id, workspace_id, workspace_name, action, target, outcome, detail)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)|}
    ~args:
      [ Float e.au_at
      ; Text e.au_actor
      ; int_opt e.au_actor_id
      ; workspace_id
      ; workspace_name
      ; Text e.au_action
      ; Text e.au_target
      ; Text e.au_outcome
      ; Text e.au_detail
      ]

let audit_row s =
  { au_id        = int_col s 0
  ; au_at        = float_col s 1
  ; au_actor     = text_col s 2
  ; au_actor_id  = int_opt_col s 3
  ; au_workspace = int_opt_col s 4 |> Option.map (fun w -> (WorkspaceId w, text_col s 5))
  ; au_action    = text_col s 6
  ; au_target    = text_col s 7
  ; au_outcome   = text_col s 8
  ; au_detail    = text_col s 9
  }

(* Newest first, older than entry [before]: a workspace's ([`Workspace]),
   or everything ([`All]). *)
let audit_entries store ~scope ?before ~limit () =
  let whose, whose_args =
    match scope with
    | `All -> ("1", [])
    | `Workspace w -> ("workspace_id = ?", [ ws w ])
  in
  let older, older_args =
    match before with
    | Some id -> (" AND id < ?", [ Int id ])
    | None -> ("", [])
  in
  let sql =
    "SELECT id, at, actor, actor_id, workspace_id, workspace_name, action, target, outcome, detail"
    ^ " FROM audit WHERE " ^ whose ^ older ^ " ORDER BY id DESC LIMIT ?"
  in
  query store sql ~args:(whose_args @ older_args @ [ Int limit ]) audit_row

(* Entries older than a year, which nobody keeps: -> how many. *)
let forget_old_audit store =
  exec store "DELETE FROM audit WHERE at <= unixepoch() - 365 * 86400";
  changes store

(* --- Memberships --- *)

let membership store ~workspace ~user =
  query_one store "SELECT access FROM memberships WHERE workspace_id = ? AND user_id = ?"
    ~args:[ ws workspace; Int user ] (fun s -> access_col s 0)

let set_membership store ~workspace ~user access =
  exec store
    {|INSERT INTO memberships (workspace_id, user_id, access) VALUES (?, ?, ?)
      ON CONFLICT (workspace_id, user_id) DO UPDATE SET access = excluded.access|}
    ~args:[ ws workspace; Int user; Text (Access.to_string access) ]

let remove_membership store ~workspace ~user =
  exec store "DELETE FROM memberships WHERE workspace_id = ? AND user_id = ?"
    ~args:[ ws workspace; Int user ]

(* A workspace's members: (user, access), by name. *)
let members store ~workspace =
  let sql =
    {|SELECT u.id, u.name, u.role, u.created_at, m.access
      FROM memberships m JOIN users u ON u.id = m.user_id
      WHERE m.workspace_id = ? ORDER BY u.name COLLATE NOCASE|}
  in
  query store sql ~args:[ ws workspace ] (fun s -> (user_of s, access_col s 4))

type invite = {
  invite_id         : int;
  invite_membership : (workspace_id * Access.t) option;   (* given with the account *)
  invite_created    : float;
  invite_expires    : float;
}

let invite_cols = "id, role, workspace_id, access, created_at, expires_at"

let invite_of s =
  { invite_id         = int_col s 0
  ; invite_membership = int_opt_col s 2 |> Option.map (fun w -> (WorkspaceId w, access_col s 3))
  ; invite_created    = float_col s 4
  ; invite_expires    = float_col s 5
  }

(* Expired invites are cleared out when a new one is made. *)
let add_invite store ~token_hash ?membership ~expires_at () =
  let now = Unix.gettimeofday () in
  let workspace_id, access =
    match membership with
    | Some (w, a) -> (ws w, Text (Access.to_string a))
    | None -> (Null, Null)
  in
  exec store "DELETE FROM invites WHERE expires_at < ?" ~args:[ Float now ];
  exec store
    {|INSERT INTO invites (token_hash, role, workspace_id, access, created_at, expires_at)
      VALUES (?, ?, ?, ?, ?, ?)|}
    ~args:
      [ Text token_hash
      ; Text "user"   (* an invite makes a user; its permissions are granted after *)
      ; workspace_id
      ; access
      ; Float now
      ; Float expires_at
      ]

(* Unexpired invites, newest first. *)
let list_invites store =
  let sql = "SELECT " ^ invite_cols ^ " FROM invites WHERE expires_at >= ? ORDER BY created_at DESC" in
  query store sql ~args:[ Float (Unix.gettimeofday ()) ] invite_of

(* The unexpired invite with this token hash. *)
let find_invite store ~token_hash =
  let sql = "SELECT " ^ invite_cols ^ " FROM invites WHERE token_hash = ? AND expires_at >= ?" in
  query_one store sql ~args:[ Text token_hash; Float (Unix.gettimeofday ()) ] invite_of

let get_invite store id =
  let sql = "SELECT " ^ invite_cols ^ " FROM invites WHERE id = ?" in
  query_one store sql ~args:[ Int id ] invite_of

let delete_invite store id = exec store "DELETE FROM invites WHERE id = ?" ~args:[Int id]

(* --- Settings --- *)

let get_setting store key =
  query_one store "SELECT value FROM settings WHERE key = ?" ~args:[Text key] (fun s -> text_col s 0)

let set_setting store key value =
  exec store "INSERT INTO settings (key, value) VALUES (?, ?)
              ON CONFLICT(key) DO UPDATE SET value = excluded.value" ~args:[Text key; Text value]

(* --- Sources added from the admin UI --- *)

(* (workspace, name, spec), oldest first. *)
let added_sources store =
  query store "SELECT workspace_id, name, spec FROM sources ORDER BY added_at"
    (fun s -> (WorkspaceId (int_col s 0), text_col s 1, text_col s 2))

let add_source store ~workspace ~name ~spec =
  exec store "INSERT OR REPLACE INTO sources (workspace_id, name, spec, added_at) VALUES (?, ?, ?, ?)"
    ~args:[ws workspace; Text name; Text spec; Float (Unix.gettimeofday ())]

let remove_source store ~workspace ~name =
  exec store "DELETE FROM sources WHERE workspace_id = ? AND name = ?" ~args:[ws workspace; Text name]

(* --- Source entries --- *)

type source_entry = {
  se_id          : string;
  se_name        : string;
  se_fingerprint : string;
  se_hash        : doc_hash;
  se_path        : string;
}

let load_source_entries store ~workspace ~source =
  let entry s =
    { se_id          = text_col s 0
    ; se_name        = text_col s 1
    ; se_fingerprint = text_col s 2
    ; se_hash        = DocHash (text_col s 3)
    ; se_path        = text_col s 4
    }
  in
  query store
    "SELECT entry_id, name, fingerprint, hash, path FROM source_entries WHERE workspace_id = ? AND source = ?"
    ~args:[ ws workspace; Text source ]
    entry

let save_source_entry store ~workspace ~source (e : source_entry) =
  let (DocHash hash) = e.se_hash in
  exec store
    {|INSERT INTO source_entries (workspace_id, source, entry_id, name, fingerprint, hash, path)
      VALUES (?, ?, ?, ?, ?, ?, ?)
      ON CONFLICT (workspace_id, source, entry_id) DO UPDATE SET
        name = excluded.name, fingerprint = excluded.fingerprint,
        hash = excluded.hash, path = excluded.path|}
    ~args:
      [ ws workspace
      ; Text source
      ; Text e.se_id
      ; Text e.se_name
      ; Text e.se_fingerprint
      ; Text hash
      ; Text e.se_path
      ]

let delete_source_entry store ~workspace ~source ~entry_id =
  exec store "DELETE FROM source_entries WHERE workspace_id = ? AND source = ? AND entry_id = ?"
    ~args:[ws workspace; Text source; Text entry_id]

(* What a source holds, for the admin UI: each entry with its doc (the doc
   of its content; several entries may share one).  Newest first. *)
type source_file = {
  sf_name   : string;
  sf_doc_id : int;
  sf_status : Doc_status.t;
  sf_posts  : int;    (* dweets made from its doc *)
}

let source_files store ~workspace ~source =
  let file s =
    { sf_name   = text_col s 0
    ; sf_doc_id = int_col s 1
    ; sf_status = Doc_status.of_string (text_col s 2)
    ; sf_posts  = int_col s 3
    }
  in
  query store
    {|SELECT e.name, d.id, d.status, (SELECT COUNT(*) FROM dweets w WHERE w.doc_id = d.id)
      FROM source_entries e JOIN docs d ON d.workspace_id = e.workspace_id AND d.hash = e.hash
      WHERE e.workspace_id = ? AND e.source = ? ORDER BY e.rowid DESC|}
    ~args:[ ws workspace; Text source ]
    file

(* --- Garbage collection: what Liveness traces from, what Gc deletes ---
   The rules for what may be deleted live in Liveness; these are only its
   inputs (the tasks that can still run) and the deletions. *)

(* A task that can still run, with its doc — a root for Liveness. *)
type root_task = {
  rt_doc_id   : int;
  rt_hash     : doc_hash;
  rt_has_text : bool;          (* the doc's full text is stored *)
  rt_kind     : Task.kind;
  rt_status   : Task.Status.t;
}

(* Every task not done (pending, running, failed, cancelled), of every doc or
   of the doc with [hash]. *)
let root_tasks ?hash store =
  let one_doc, args =
    match hash with
    | Some (DocHash h) -> (" AND d.hash = ?", [ Text h ])
    | None -> ("", [])
  in
  let sql =
    {|SELECT d.id, d.hash, EXISTS (SELECT 1 FROM doc_texts x WHERE x.doc_hash = d.hash),
             k.kind, k.payload, k.status
      FROM tasks k JOIN docs d ON d.id = k.doc_id
      WHERE k.status <> 'done'|}
    ^ one_doc
  in
  (* a row whose kind, payload or status no longer parses is skipped *)
  let root s =
    match Task.kind_of_name_payload (text_col s 3) (text_col s 4), Task.Status.of_string (text_col s 5) with
    | Some rt_kind, Some rt_status ->
        Some
          { rt_doc_id   = int_col s 0
          ; rt_hash     = DocHash (text_col s 1)
          ; rt_has_text = bool_col s 2
          ; rt_kind
          ; rt_status
          }
    | _ -> None
  in
  query store sql ~args root
  |> List.filter_map Fun.id

(* Local files of the entries holding a doc's content, in its workspace. *)
let entry_paths store doc_id =
  query store
    {|SELECT e.path FROM source_entries e JOIN docs d ON d.workspace_id = e.workspace_id AND d.hash = e.hash
      WHERE d.id = ?|} ~args:[Int doc_id] (fun s -> text_col s 0)

(* Every entry's local file with the content it holds: which doc a cached
   copy belongs to. *)
let entry_owners store =
  query store "SELECT path, hash FROM source_entries" (fun s -> (text_col s 0, DocHash (text_col s 1)))

(* Docs that have OCR page texts, with their hashes. *)
let docs_with_pages store =
  query store
    "SELECT DISTINCT p.doc_id, d.hash FROM doc_pages p JOIN docs d ON d.id = p.doc_id"
    (fun s -> (int_col s 0, DocHash (text_col s 1)))

(* Startup repair: an OCR page task marked done must have its page text
   until the doc's full text is stored.  One whose text is missing (lost to
   a crash or a hand-edited database) is run again — or, for a removed doc,
   cancelled, so it runs again if the doc comes back.  -> tasks repaired *)
let repair_lost_ocr_pages store =
  exec store
    {|UPDATE tasks SET
        status = CASE WHEN (SELECT d.status FROM docs d WHERE d.id = tasks.doc_id) = 'removed'
                      THEN 'cancelled' ELSE 'pending' END,
        updated_at = unixepoch()
      WHERE kind = ? AND status = 'done'
        AND NOT EXISTS (SELECT 1 FROM docs d JOIN doc_texts x ON x.doc_hash = d.hash
                        WHERE d.id = tasks.doc_id)
        AND NOT EXISTS (SELECT 1 FROM doc_pages p WHERE p.doc_id = tasks.doc_id
                        AND p.page_n = CAST(json_extract(tasks.payload, '$.page_n') AS INTEGER))|}
    ~args:[Text Task.Name.ocr_page];
  changes store

(* -> number of page texts deleted *)
let delete_doc_pages store doc_id =
  exec store "DELETE FROM doc_pages WHERE doc_id = ?" ~args:[Int doc_id];
  changes store


(* Removed docs that nothing refers to — no POIs, no posts, in no
   synthesis — once removed before [before]: deleted with their tasks,
   text and page texts.  If the content comes back it starts as a new doc.
   A removed doc something refers to keeps its row (its posts name it).
   -> docs deleted *)
let evict_removed_docs store ~before =
  let delete_evicted () =
    exec store "DELETE FROM tasks WHERE doc_id IN (SELECT id FROM evict)";
    exec store "DELETE FROM doc_pages WHERE doc_id IN (SELECT id FROM evict)";
    exec store "DELETE FROM docs WHERE id IN (SELECT id FROM evict)";
    delete_unused_texts store "SELECT hash FROM evict"
  in
  let evict () =
    exec store {|CREATE TEMP TABLE IF NOT EXISTS evict (id INTEGER PRIMARY KEY, hash TEXT)|};
    exec store "DELETE FROM evict";
    exec store
      {|INSERT INTO evict SELECT d.id, d.hash FROM docs d
        WHERE d.status = 'removed' AND d.removed_at < ?
          AND NOT EXISTS (SELECT 1 FROM pois p WHERE p.doc_id = d.id)
          AND NOT EXISTS (SELECT 1 FROM dweets w WHERE w.doc_id = d.id)
          -- uncorrelated: the syntheses' doc ids are read once, not per doc
          AND d.id NOT IN (SELECT j.value FROM syntheses s, json_each(s.source_doc_ids) j)|}
      ~args:[ Float before ];
    let evicted = count store "SELECT COUNT(*) FROM evict" in
    if evicted > 0 then delete_evicted ();
    evicted
  in
  with_transaction store evict

(* --- Free space in the database file ---
   Deleted rows leave free pages, which SQLite reuses but never returns to
   the disk on its own.  In incremental auto-vacuum mode (new databases;
   an existing one is switched by hand: PRAGMA auto_vacuum=INCREMENTAL;
   VACUUM) they can be returned in small steps. *)

(* (free pages, all pages) *)
let db_pages store =
  (count store "PRAGMA freelist_count", count store "PRAGMA page_count")

(* Return up to [max_pages] free pages to the disk.  -> bytes returned; 0
   unless the database is in incremental auto-vacuum mode. *)
let reclaim_free_space store ~max_pages =
  if count store "PRAGMA auto_vacuum" <> 2 then 0
  else begin
    let before, _ = db_pages store in
    exec_exn store.db (Printf.sprintf "PRAGMA incremental_vacuum(%d)" max_pages);
    let after, _ = db_pages store in
    (before - after) * count store "PRAGMA page_size"
  end

(* Forget entries of sources that are no longer configured: [sources] are
   (workspace, name). *)
let delete_source_entries_except store ~sources =
  let placeholders = sources |> List.map (fun _ -> "(?, ?)") |> String.concat "," in
  let args = List.concat_map (fun (w, name) -> [ ws w; Text name ]) sources in
  if sources = [] then exec store "DELETE FROM source_entries"
  else
    exec store
      (Printf.sprintf "DELETE FROM source_entries WHERE (workspace_id, source) NOT IN (%s)" placeholders)
      ~args

(* --- Doc lifecycle ---
   A doc is 'removed' when no source holds its content any more.  Its pending
   tasks become 'cancelled' (posts/POIs/syntheses stay); if the content comes
   back, [revive_doc] puts them back to 'pending'. *)

let get_doc_status store doc_id =
  query_one store "SELECT status FROM docs WHERE id = ?" ~args:[Int doc_id]
    (fun s -> Doc_status.of_string (text_col s 0))

(* Returns the number of tasks cancelled. *)
let mark_doc_removed store doc_id =
  let remove () =
    exec store "UPDATE docs SET status = 'removed', removed_at = ? WHERE id = ?"
      ~args:[ Float (Unix.gettimeofday ()); Int doc_id ];
    exec store "UPDATE tasks SET status = 'cancelled', updated_at = unixepoch() WHERE doc_id = ? AND status = 'pending'"
      ~args:[ Int doc_id ];
    changes store
  in
  with_transaction store remove

(* Put a task back to 'pending' without charging an attempt (the backend was
   down, not the task's fault). *)
let mark_task_pending store id = set_task_status store id Task.Status.Pending

(* Dead-letter a task at once, without retries: it ran, but its result is
   unusable and running it again would give the same. *)
let mark_task_dead store id msg =
  exec store "UPDATE tasks SET status = 'failed', attempts = ?, error = ?, updated_at = ? WHERE id = ?"
    ~args:[Int max_task_attempts; Text msg; Float (Unix.gettimeofday ()); Int id]

(* A doc's OCR produced nothing usable.  Forget the pages and their tasks and
   record a dead-lettered Render task carrying [error], in one step: the doc
   shows as failed, and retrying it counts the pages again and OCRs them all
   (e.g. after switching the OCR model). *)
let reset_ocr_as_failed store doc_id ~error =
  let reset () =
    let now = Unix.gettimeofday () in
    exec store "DELETE FROM doc_pages WHERE doc_id = ?" ~args:[ Int doc_id ];
    exec store "DELETE FROM tasks WHERE doc_id = ? AND kind = ?" ~args:[ Int doc_id; Text Task.Name.ocr_page ];
    exec store
      {|INSERT INTO tasks (doc_id, kind, payload, status, error, attempts, created_at, updated_at)
        VALUES (?, ?, ?, 'failed', ?, ?, ?, ?)|}
      ~args:
        [ Int doc_id
        ; Text (Task.kind_name Task.Render)
        ; Text (Task.payload_of_kind Task.Render)
        ; Text error
        ; Int max_task_attempts
        ; Float now
        ; Float now
        ]
  in
  with_transaction store reset

let mark_task_cancelled store id = set_task_status store id Task.Status.Cancelled

(* Undo [mark_doc_removed].  Returns the requeued tasks (push them onto the
   in-memory queue); the doc's status reflects what is left to do. *)
let revive_doc store doc_id =
  let revive () =
    let tasks = load_tasks store ~where:"t.status = 'cancelled' AND t.doc_id = ?" ~args:[ Int doc_id ] in
    exec store "UPDATE tasks SET status = 'pending', updated_at = unixepoch() WHERE doc_id = ? AND status = 'cancelled'"
      ~args:[ Int doc_id ];
    exec store
      (Str.global_replace (Str.regexp_string "@DOC_WORK@") doc_work
         {|UPDATE docs SET status = CASE
             WHEN EXISTS (SELECT 1 FROM tasks WHERE doc_id = ?1 AND status IN ('pending','running') AND @DOC_WORK@)
               THEN 'processing'
             WHEN EXISTS (SELECT 1 FROM tasks WHERE doc_id = ?1 AND status = 'failed' AND @DOC_WORK@)
               THEN 'failed'
             ELSE 'done' END,
           removed_at = NULL
           WHERE id = ?1|})
      ~args:[ Int doc_id ];
    tasks
  in
  with_transaction store revive

(* (id, workspace, hash, source) of every doc not yet marked removed. *)
let live_docs store =
  query store "SELECT id, workspace_id, hash, source FROM workspace_docs WHERE status <> 'removed'"
    (fun s -> (int_col s 0, WorkspaceId (int_col s 1), DocHash (text_col s 2), text_col s 3))

(* --- POIs --- *)

(* The columns a point is read from, in order (with a table prefix). *)
let poi_cols ?(t = "") () = String.concat ", " (List.map (fun c -> t ^ c) [ "fact"; "tags"; "fields"; "quote"; "page" ])

(* fact, tags, fields, quote, page *)
let poi_of_cols s i =
  let fields =
    match Yojson.Basic.from_string (text_col s (i + 2)) with
    | json -> Field.values_of_json json
    | exception Yojson.Json_error _ -> []
  in
  let cite = text_opt_col s (i + 3) |> Option.map (fun quote -> { Cite.quote; page = int_opt_col s (i + 4) }) in
  { fact = text_col s i
  ; tags = tags_of_json (text_col s (i + 1))
  ; fields
  ; cite
  }

let quote_value (p : poi) = text_opt (Option.map (fun (c : Cite.t) -> c.quote) p.cite)
let page_value (p : poi) =
  match p.cite with
  | Some { page = Some n; _ } -> Int n
  | _ -> Null

let fields_json (p : poi) = Yojson.Basic.to_string (Field.values_to_json p.fields)

(* A point's indexed values, as its fields are now. *)
let index_poi store poi_id (p : poi) =
  exec store "DELETE FROM poi_values WHERE poi_id = ?" ~args:[ Int poi_id ];
  let row (name, value) =
    Field.index value
    |> List.iter (fun (key, num) ->
           exec store "INSERT INTO poi_values (poi_id, field, key, num) VALUES (?,?,?,?)"
             ~args:[ Int poi_id; Text name; Text key; Option.fold ~none:Null ~some:(fun n -> Float n) num ])
  in
  List.iter row p.fields

(* Within the same (doc, chunk_idx), if an existing POI has a similar fact,
   merge it (pick longer fields, union tags) and return None.
   Otherwise insert a new POI and return Some id. *)
let insert_poi_merge store doc_id chunk_idx (p : poi) =
  let candidates =
    query store ("SELECT id, " ^ poi_cols () ^ " FROM pois WHERE doc_id = ? AND chunk_idx = ?")
      ~args:[ Int doc_id; Int chunk_idx ]
      (fun s -> (int_col s 0, poi_of_cols s 1))
  in
  let merge (id, existing) =
    let merged = Generate.merge_pois existing p in
    exec store "UPDATE pois SET fact=?, tags=?, fields=?, quote=?, page=? WHERE id=?"
      ~args:[ Text merged.fact; Text (tags_to_json merged.tags); Text (fields_json merged); quote_value merged; page_value merged; Int id ];
    index_poi store id merged
  in
  let insert () =
    exec store
      {|INSERT INTO pois (doc_id, chunk_idx, fact, tags, fields, created_at, quote, page)
        VALUES (?,?,?,?,?,?,?,?)|}
      ~args:
        [ Int doc_id
        ; Int chunk_idx
        ; Text p.fact
        ; Text (tags_to_json p.tags)
        ; Text (fields_json p)
        ; Float (Unix.gettimeofday ())
        ; quote_value p
        ; page_value p
        ];
    let id = last_id store in
    index_poi store id p;
    id
  in
  match List.find_opt (fun (_, (other : poi)) -> Generate.similar p.fact other.fact) candidates with
  | Some found ->
      merge found;
      None
  | None ->
      Some (insert ())

let get_poi_by_id store id =
  query_one store ("SELECT " ^ poi_cols () ^ " FROM pois WHERE id = ? LIMIT 1") ~args:[Int id]
    (fun s -> poi_of_cols s 0)

let mark_poi_synthesized store poi_id =
  exec store "UPDATE pois SET synthesized_at = ? WHERE id = ?"
    ~args:[Float (Unix.gettimeofday ()); Int poi_id]

(* Every POI that went into a synthesis is used, not just its seed: a used
   POI won't seed another synthesis of nearly the same material. *)
let mark_pois_synthesized store ids =
  with_transaction store (fun () -> List.iter (mark_poi_synthesized store) ids)

(* The existing synthesis sharing the most POIs with [ids]:
   Some (synthesis id, shared count), or None if none shares any. *)
let max_synthesis_overlap store ids =
  let placeholders = ids |> List.map (fun _ -> "?") |> String.concat "," in
  let sql =
    Printf.sprintf
      {|SELECT s.id, COUNT(*) FROM syntheses s, json_each(s.source_pois) j
        WHERE j.value IN (%s) GROUP BY s.id ORDER BY 2 DESC LIMIT 1|}
      placeholders
  in
  if ids = [] then None
  else query_one store sql ~args:(List.map (fun i -> Int i) ids) (fun s -> (int_col s 0, int_col s 1))

let add_poi_correction store poi_id correction =
  let current =
    query_one store "SELECT COALESCE(corrections, '[]') FROM pois WHERE id = ? LIMIT 1" ~args:[ Int poi_id ]
      (fun s -> tags_of_json (text_col s 0))
    |> Option.value ~default:[]
  in
  exec store "UPDATE pois SET corrections = ? WHERE id = ?"
    ~args:[ Text (tags_to_json (current @ [ correction ])); Int poi_id ]

let get_chunk_corrections store doc_id chunk_idx =
  query store {|SELECT corrections FROM pois
                WHERE doc_id = ? AND chunk_idx = ? AND corrections IS NOT NULL|}
    ~args:[Int doc_id; Int chunk_idx] (fun s -> tags_of_json (text_col s 0))
  |> List.concat

(* Flag a dweet: change its status, store the correction on its source POI,
   and mark the doc for recompile on the next watcher tick. *)
let flag_dweet store dweet_id comment =
  let poi_id =
    query_one store "SELECT poi_id FROM dweets WHERE id = ? LIMIT 1" ~args:[ Int dweet_id ] (fun s -> int_opt_col s 0)
    |> Option.join
  in
  let correct poi_id =
    if String.trim comment <> "" then add_poi_correction store poi_id comment;
    exec store "UPDATE docs SET needs_recompile = 1 WHERE id = (SELECT doc_id FROM pois WHERE id = ?)"
      ~args:[ Int poi_id ]
  in
  exec store "UPDATE dweets SET status = 'flagged' WHERE id = ?" ~args:[ Int dweet_id ];
  Option.iter correct poi_id

let docs_needing_recompile store =
  query store "SELECT id, file_name, file_path, hash FROM docs WHERE needs_recompile = 1"
    (fun s -> (int_col s 0, doc_of_cols s 1))

let set_needs_recompile store doc_id on =
  exec store "UPDATE docs SET needs_recompile = ? WHERE id = ?" ~args:[ bool_value on; Int doc_id ]

let set_doc_boost store doc_id (b : Boost.t) =
  exec store "UPDATE docs SET boost = ? WHERE id = ?" ~args:[Int (Boost.to_int b); Int doc_id]

let get_all_boosts store =
  query store "SELECT id, boost FROM docs WHERE boost != 0"
    (fun s -> (int_col s 0, Boost.of_int (int_col s 1)))

let set_doc_lang store doc_id lang =
  exec store "UPDATE docs SET lang = ? WHERE id = ?" ~args:[Text lang; Int doc_id]

let get_doc_lang store doc_id =
  query_one store "SELECT lang FROM docs WHERE id = ? LIMIT 1" ~args:[ Int doc_id ] (fun s -> text_col s 0)
  |> Option.value ~default:"en"

(* --- Vectors (Meaning) --- *)

let set_poi_vectors store ~model vectors =
  with_transaction store (fun () ->
    List.iter (fun (poi_id, v) ->
      exec store "INSERT OR REPLACE INTO poi_vectors (poi_id, model, dim, vec) VALUES (?,?,?,?)"
        ~args:[ Int poi_id; Text model; Int (Array.length v); Blob (Meaning.to_blob v) ])
      vectors)

(* A doc's points that have no vector for [model], with the text to embed. *)
let pois_without_vector store ~doc_id ~model =
  query store
    ("SELECT p.id, " ^ poi_cols ~t:"p." () ^ {| FROM pois p
      WHERE p.doc_id = ?
      AND NOT EXISTS (SELECT 1 FROM poi_vectors v WHERE v.poi_id = p.id AND v.model = ?)
      ORDER BY p.id|})
    ~args:[ Int doc_id; Text model ]
    (fun s -> (int_col s 0, poi_of_cols s 1))

(* Docs of a workspace with points that have no vector for [model] and no
   embed task already waiting. *)
let docs_without_vectors store w ~model =
  query store
    {|SELECT DISTINCT d.id FROM docs d JOIN pois p ON p.doc_id = d.id
      WHERE d.workspace_id = ? AND d.status <> 'removed'
      AND NOT EXISTS (SELECT 1 FROM poi_vectors v WHERE v.poi_id = p.id AND v.model = ?)
      AND NOT EXISTS (SELECT 1 FROM tasks t WHERE t.doc_id = d.id AND t.kind = ? AND t.status IN ('pending','running'))
      ORDER BY d.id|}
    ~args:[ ws w; Text model; Text Task.Name.embed ] (fun s -> int_col s 0)

let poi_vector store poi_id ~model =
  query_one store "SELECT vec FROM poi_vectors WHERE poi_id = ? AND model = ?" ~args:[ Int poi_id; Text model ]
    (fun s -> Meaning.of_blob (Sqlite3.column_blob s 0))

(* A workspace's points with a vector for [model]: (point, its doc, vector). *)
let workspace_vectors store w ~model =
  query store
    {|SELECT v.poi_id, p.doc_id, v.vec FROM poi_vectors v
      JOIN pois p ON p.id = v.poi_id JOIN docs d ON d.id = p.doc_id
      WHERE d.workspace_id = ? AND d.status <> 'removed' AND v.model = ?
      ORDER BY v.poi_id|}
    ~args:[ ws w; Text model ]
    (fun s -> (int_col s 0, int_col s 1, Meaning.of_blob (Sqlite3.column_blob s 2)))

(* --- Synthesis candidates --- *)

(* Return poi_id + doc_id pairs of a workspace ready for synthesis:
   unsynth'd, no pending/running task already queued.  With [vectors]
   (the embedding model), for a synthesis from other documents: the point
   has a vector, and another doc of the workspace has points with one;
   without, for a synthesis from the point's own doc: it has >= 2 POIs.
   Random order so each loop tick covers different seeds. *)
let find_synthesis_seeds store w ~vectors ~limit =
  let condition, args =
    match vectors with
    | None -> ("p.doc_id IN (SELECT doc_id FROM pois GROUP BY doc_id HAVING COUNT(*) >= 2)", [])
    | Some model ->
        ( {|p.id IN (SELECT poi_id FROM poi_vectors WHERE model = ?)
           AND EXISTS (SELECT 1 FROM poi_vectors v2 JOIN pois p2 ON p2.id = v2.poi_id JOIN workspace_docs d2 ON d2.id = p2.doc_id
                       WHERE d2.workspace_id = d.workspace_id AND d2.id <> d.id AND d2.status <> 'removed' AND v2.model = ?)|},
          [ Text model; Text model ] )
  in
  (* the sets are found once each: per candidate, they would scan the tasks
     table for every point (a second on a large library) *)
  query store
    (Printf.sprintf
       {|WITH busy AS (SELECT CAST(json_extract(payload, '$.poi_id') AS INTEGER) AS poi FROM tasks
                       WHERE kind = ? AND status IN ('pending','running'))
         SELECT p.id, d.id
         FROM pois p JOIN workspace_docs d ON d.id = p.doc_id
         WHERE d.workspace_id = ? AND p.synthesized_at IS NULL
         AND d.status <> 'removed'
         AND %s
         AND p.id NOT IN (SELECT poi FROM busy)
         ORDER BY RANDOM() LIMIT ?|}
       condition)
    ~args:([ Text Task.Name.synthesize; ws w ] @ args @ [ Int limit ]) (fun s -> (int_col s 0, int_col s 1))

(* POIs of the same doc to synthesize with [poi_id]: ones not yet used in a
   synthesis first, then by distance in the doc. *)
let find_same_doc_companions store poi_id ~limit =
  query store
    {|SELECT p2.id FROM pois p
      JOIN pois p2 ON p2.doc_id = p.doc_id AND p2.id <> p.id
      WHERE p.id = ?
      ORDER BY (p2.synthesized_at IS NOT NULL) ASC,
               ABS(p2.chunk_idx - p.chunk_idx) ASC, p2.id ASC
      LIMIT ?|} ~args:[Int poi_id; Int limit] (fun s -> int_col s 0)

(* --- The lab ---
   Only storage: what a trial does is Lab's and the pipeline's. *)

let lab_draft store w =
  query_one store "SELECT mode FROM lab_drafts WHERE workspace_id = ?" ~args:[ ws w ] (fun s -> text_col s 0)

let set_lab_draft store w ~by doc =
  exec store
    {|INSERT INTO lab_drafts (workspace_id, mode, updated_at, updated_by) VALUES (?,?,?,?)
      ON CONFLICT (workspace_id) DO UPDATE SET mode = excluded.mode, updated_at = excluded.updated_at,
                                               updated_by = excluded.updated_by|}
    ~args:[ ws w; Text doc; Float (Unix.gettimeofday ()); Text by ]

type trial = {
  trial_id        : int;
  trial_workspace : workspace_id;
  trial_mode      : string;   (* the mode's JSON *)
  trial_docs      : int list;
  trial_chunks    : int;      (* per doc; 0: all *)
  trial_at        : float;
  trial_by        : string;
}

let trial_cols = "id, workspace_id, mode, docs, chunks, created_at, created_by"
let trial_of s =
  { trial_id        = int_col s 0
  ; trial_workspace = WorkspaceId (int_col s 1)
  ; trial_mode      = text_col s 2
  ; trial_docs      = pois_of_json (text_col s 3)
  ; trial_chunks    = int_col s 4
  ; trial_at        = float_col s 5
  ; trial_by        = text_col s 6
  }

let insert_trial store w ~by ~mode ~docs ~chunks =
  exec store
    "INSERT INTO trials (workspace_id, mode, docs, chunks, created_at, created_by) VALUES (?,?,?,?,?,?)"
    ~args:[ ws w; Text mode; Text (pois_to_json docs); Int chunks; Float (Unix.gettimeofday ()); Text by ];
  last_id store

let get_trial store id =
  query_one store ("SELECT " ^ trial_cols ^ " FROM trials WHERE id = ?") ~args:[ Int id ] trial_of

let workspace_trials store w =
  query store ("SELECT " ^ trial_cols ^ " FROM trials WHERE workspace_id = ? ORDER BY id DESC") ~args:[ ws w ] trial_of

let insert_trial_point store ~trial ~doc_id ~chunk_idx (p : poi) =
  exec store
    "INSERT INTO trial_points (trial_id, doc_id, chunk_idx, fact, tags, fields, created_at, quote, page) VALUES (?,?,?,?,?,?,?,?,?)"
    ~args:
      [ Int trial
      ; Int doc_id
      ; Int chunk_idx
      ; Text p.fact
      ; Text (tags_to_json p.tags)
      ; Text (fields_json p)
      ; Float (Unix.gettimeofday ())
      ; quote_value p
      ; page_value p
      ];
  last_id store

(* (trial, its point) *)
let get_trial_point store id =
  query_one store ("SELECT trial_id, " ^ poi_cols () ^ " FROM trial_points WHERE id = ?") ~args:[ Int id ]
    (fun s -> (int_col s 0, poi_of_cols s 1))

(* (id, doc id, chunk, the point), in the order found *)
let trial_points store trial =
  query store ("SELECT id, doc_id, chunk_idx, " ^ poi_cols () ^ " FROM trial_points WHERE trial_id = ? ORDER BY doc_id, chunk_idx, id")
    ~args:[ Int trial ] (fun s -> (int_col s 0, int_col s 1, int_col s 2, poi_of_cols s 3))

let insert_trial_post store ~trial ~point_id (d : dweet) =
  exec store
    {|INSERT OR IGNORE INTO trial_posts (trial_id, point_id, content, tags, diagram, created_at)
      VALUES (?,?,?,?,?,?)|}
    ~args:[ Int trial; Int point_id; Text d.content; Text (tags_to_json d.tags); text_opt d.diagram; Float d.created_at ]

(* point id -> (content, diagram) *)
let trial_posts store trial =
  query store "SELECT point_id, content, diagram FROM trial_posts WHERE trial_id = ?" ~args:[ Int trial ]
    (fun s -> (int_col s 0, (text_col s 1, text_opt_col s 2)))

let insert_trial_synthesis store ~trial ~point_id ~sources (syn : synthesis) =
  exec store
    {|INSERT OR REPLACE INTO trial_syntheses (trial_id, point_id, sources, content, tags, diagram, created_at)
      VALUES (?,?,?,?,?,?,?)|}
    ~args:[ Int trial; Int point_id; Text (pois_to_json sources); Text syn.content; Text (tags_to_json syn.tags);
            text_opt syn.diagram; Float syn.created_at ]

(* seed point id -> (the points it was written from, seed first; content, diagram) *)
let trial_syntheses store trial =
  query store "SELECT point_id, sources, content, diagram FROM trial_syntheses WHERE trial_id = ? ORDER BY id" ~args:[ Int trial ]
    (fun s -> (int_col s 0, (pois_of_json (text_col s 1), text_col s 2, text_opt_col s 3)))

(* Tasks of a trial of [kind] waiting or running. *)
let trial_waiting store trial ~kind =
  count store "SELECT COUNT(*) FROM tasks WHERE kind = ? AND status IN ('pending','running') AND CAST(json_extract(payload, '$.trial_id') AS INTEGER) = ?"
    ~args:[ Text kind; Int trial ]

(* Whether syntheses were asked for, or made, in a trial. *)
let trial_synthesis_started store trial =
  exists store "SELECT 1 FROM tasks WHERE kind = ? AND CAST(json_extract(payload, '$.trial_id') AS INTEGER) = ? LIMIT 1"
    ~args:[ Text Task.Name.trial_synthesize; Int trial ]
  || exists store "SELECT 1 FROM trial_syntheses WHERE trial_id = ? LIMIT 1" ~args:[ Int trial ]

(* A trial's posts or syntheses, and their tasks, cleared to be written again;
   its mode becomes [mode] (the draft as it is now). *)
let reset_trial_stage store trial ~mode stage =
  let kind, table = match stage with
    | `Posts -> (Task.Name.trial_post, "trial_posts")
    | `Syntheses -> (Task.Name.trial_synthesize, "trial_syntheses") in
  with_transaction store (fun () ->
    exec store "UPDATE trials SET mode = ? WHERE id = ?" ~args:[ Text mode; Int trial ];
    exec store "DELETE FROM tasks WHERE kind = ? AND CAST(json_extract(payload, '$.trial_id') AS INTEGER) = ?"
      ~args:[ Text kind; Int trial ];
    exec store (Printf.sprintf "DELETE FROM %s WHERE trial_id = ?" table) ~args:[ Int trial ])

(* A trial's tasks by state: (waiting or running, failed). *)
let trial_progress store trial =
  query_one store
    (Printf.sprintf
       {|SELECT COALESCE(SUM(status IN ('pending', 'running')), 0), COALESCE(SUM(status = 'failed'), 0)
         FROM tasks WHERE kind IN (%s) AND CAST(json_extract(payload, '$.trial_id') AS INTEGER) = ?|}
       Task.Name.trial_list)
    ~args:[ Int trial ] (fun s -> (int_col s 0, int_col s 1))
  |> Option.value ~default:(0, 0)

(* A workspace's trials and all they left, but its [keep] newest; their
   tasks not yet done go too (one already queued finds its trial gone and
   does nothing). *)
let delete_trials ?(keep = 0) store w =
  with_transaction store (fun () ->
    exec store "CREATE TEMP TABLE IF NOT EXISTS gone_trials (id INTEGER PRIMARY KEY)";
    exec store "DELETE FROM gone_trials";
    exec store "INSERT INTO gone_trials SELECT id FROM trials WHERE workspace_id = ? ORDER BY id DESC LIMIT -1 OFFSET ?"
      ~args:[ ws w; Int keep ];
    exec store
      (Printf.sprintf
         {|DELETE FROM tasks WHERE kind IN (%s) AND status <> 'done'
             AND CAST(json_extract(payload, '$.trial_id') AS INTEGER) IN (SELECT id FROM gone_trials)|}
         Task.Name.trial_list);
    List.iter (fun table ->
      exec store (Printf.sprintf "DELETE FROM %s WHERE trial_id IN (SELECT id FROM gone_trials)" table))
      [ "trial_syntheses"; "trial_posts"; "trial_points" ];
    exec store "DELETE FROM trials WHERE id IN (SELECT id FROM gone_trials)")

(* --- The lab's test files: documents marked [lab], never the workspace's
   own (workspace_docs).  The files themselves are the caller's. --- *)

(* -> its id; a file whose content the workspace has already is that doc *)
let add_lab_doc store w ~name ~path ~hash:(DocHash hash) =
  exec store
    {|INSERT OR IGNORE INTO docs (workspace_id, file_name, file_path, hash, source, lab, created_at)
      VALUES (?, ?, ?, ?, 'lab', 1, ?)|}
    ~args:[ ws w; Text name; Text path; Text hash; Float (Unix.gettimeofday ()) ];
  Option.get (query_one store "SELECT id FROM docs WHERE workspace_id = ? AND hash = ?" ~args:[ ws w; Text hash ]
                (fun s -> int_col s 0))

let lab_doc_ids store w =
  query store "SELECT id FROM docs WHERE workspace_id = ? AND lab = 1" ~args:[ ws w ] (fun s -> int_col s 0)

(* Test files deleted, their texts too unless another doc shares them;
   -> the files' paths. *)
let delete_lab_docs ?id store w =
  let only = match id with Some _ -> " AND id = ?" | None -> "" in
  let args = ws w :: (match id with Some d -> [ Int d ] | None -> []) in
  let gone = query store ("SELECT file_path, hash FROM docs WHERE workspace_id = ? AND lab = 1" ^ only) ~args
      (fun s -> (text_col s 0, text_col s 1)) in
  exec store ("DELETE FROM docs WHERE workspace_id = ? AND lab = 1" ^ only) ~args;
  List.iter (fun (_, hash) ->
      exec store "DELETE FROM doc_texts WHERE doc_hash = ? AND doc_hash NOT IN (SELECT hash FROM docs)" ~args:[ Text hash ])
    gone;
  List.map fst gone

(* Its lab cleared: the workspace has started.  -> the test files' paths. *)
let clear_lab store w =
  delete_trials store w;
  exec store "DELETE FROM lab_drafts WHERE workspace_id = ?" ~args:[ ws w ];
  delete_lab_docs store w

(* A workspace's docs whose text is in, for a trial: (id, name, how many
   chunks).  Counted from the text's length, not by reading it. *)
let docs_with_text store w =
  query store
    {|SELECT d.id, d.file_name, length(CAST(x.text AS BLOB)) FROM docs d JOIN doc_texts x ON x.doc_hash = d.hash
      WHERE d.workspace_id = ? AND d.status <> 'removed' ORDER BY d.file_name COLLATE NOCASE|}
    ~args:[ ws w ] (fun s -> (int_col s 0, text_col s 1, Generate.chunk_count (int_col s 2)))

(* --- Syntheses --- *)



let insert_item_tags store item_type item_id tags =
  let insert tag =
    exec store "INSERT INTO feed_tags(item_type, item_id, tag) VALUES (?,?,?)"
      ~args:[ Text item_type; Int item_id; Text (String.lowercase_ascii tag) ]
  in
  List.iter insert tags

(* SQL expression: JSON array of current doc names for a synthesis row
   aliased [alias] (syntheses store doc ids, names live in docs). *)
let synth_doc_names alias =
  Printf.sprintf
    {|(SELECT json_group_array(dd.file_name)
        FROM json_each(%s.source_doc_ids) j JOIN docs dd ON dd.id = j.value)|} alias

let insert_synthesis store ~source_pois ~source_doc_ids ~source_docs (s : synthesis) =
  exec store
    {|INSERT INTO syntheses (content, tags, source_pois, source_doc_ids, created_at, diagram)
      VALUES (?,?,?,?,?,?)|}
    ~args:
      [ Text s.content
      ; Text (tags_to_json s.tags)
      ; Text (pois_to_json source_pois)
      ; Text (pois_to_json source_doc_ids)
      ; Float s.created_at
      ; text_opt s.diagram
      ];
  let id = last_id store in
  insert_item_tags store "synthesis" id s.tags;
  { s with id; source_pois; source_docs }

(* --- Dweets --- *)

(* id, content, tags, doc name, created_at, diagram *)
let dweet_of_cols s =
  { id           = int_col s 0
  ; content      = text_col s 1
  ; tags         = tags_of_json (text_col s 2)
  ; source_doc   = text_col s 3
  ; created_at   = float_col s 4
  ; diagram      = col_diagram s 5
  ; doc_position = None
  }

(* How far into its doc a POI's chunk is, 0 to 1. *)
let get_poi_doc_position store poi_id =
  query_one store
    {|SELECT CAST(p.chunk_idx AS REAL) /
             CAST((SELECT MAX(p2.chunk_idx)+1 FROM pois p2 WHERE p2.doc_id=p.doc_id) AS REAL)
      FROM pois p WHERE p.id = ?|}
    ~args:[ Int poi_id ]
    (fun s -> float_opt_col s 0)
  |> Option.join

let insert_dweet store ~poi_id ~doc_id (d : dweet) =
  exec store
    {|INSERT OR IGNORE INTO dweets (poi_id, content, tags, doc_id, created_at, diagram)
      VALUES (?,?,?,?,?,?)|}
    ~args:
      [ Int poi_id
      ; Text d.content
      ; Text (tags_to_json d.tags)
      ; Int doc_id
      ; Float d.created_at
      ; text_opt d.diagram
      ];
  (* a point has one post: a retried task finds it already made, and gets
     that one back (last_insert_rowid would name some other row) *)
  let id =
    if changes store = 1 then begin
      let id = last_id store in
      insert_item_tags store "dweet" id d.tags;
      id
    end
    else count store "SELECT id FROM dweets WHERE poi_id = ?" ~args:[ Int poi_id ]
  in
  { d with id; doc_position = get_poi_doc_position store poi_id }

(* --- Filter search --- *)

(* Subsequence fuzzy match (port of the Haskell Text.Fuzzy match).
   Returns a score >= 0 if every character of [pat] appears in [str] in order,
   or None if the match fails.  Consecutive matched characters earn a run bonus
   so "qt" scores higher against "quantum" than "squat". *)
let fuzzy_char pat str =
  let pn = String.length pat in
  let sn = String.length str in
  let rec go pi si score run =
    if pi = pn then Some score
    else if si = sn then None
    else if pat.[pi] = str.[si] then go (pi + 1) (si + 1) (score + 1 + run) (run + 1)
    else go pi (si + 1) score 0
  in
  go 0 0 0 0

(* Split query into words; each word must independently fuzzy-match somewhere
   in [target].  Word order in the query does not matter.  Returns combined
   score or None if any word fails to match. *)
let fuzzy_score query target =
  let target = String.lowercase_ascii target in
  let add total word = Option.bind total (fun total -> Option.map (( + ) total) (fuzzy_char word target)) in
  String.trim query
  |> String.lowercase_ascii
  |> String.split_on_char ' '
  |> List.filter (( <> ) "")
  |> List.fold_left add (Some 0)

let filter_cache_ttl = 60.0

(* What the filter search offers: doc names and tags of items in the feed
   or about to be, and the labels of every source with docs. *)
type filter_hits = {
  hit_docs    : string list;
  hit_tags    : string list;
  hit_sources : string list;
}

(* Load all distinct doc names, tags and source labels from the DB (no
   caching here).  [source_label]: how a source's name is shown. *)
let load_filter_candidates store ~workspace ~source_label =
  let texts sql = query store sql ~args:[ ws workspace ] (fun s -> text_col s 0) in
  let docs =
    texts
      {|SELECT DISTINCT dc.file_name FROM dweets d JOIN docs dc ON dc.id = d.doc_id
        WHERE d.status IN ('posted','queued') AND dc.workspace_id = ?|}
  in
  let tags =
    texts
      {|SELECT DISTINCT je.value FROM dweets d JOIN docs dc ON dc.id = d.doc_id, json_each(d.tags) AS je
        WHERE d.status IN ('posted','queued') AND dc.workspace_id = ?|}
  in
  (* every source holding a doc, posts or not yet: searching for one (or for
     its kind) finds it as soon as it is added *)
  let sources =
    texts "SELECT DISTINCT source FROM workspace_docs WHERE status <> 'removed' AND source <> '' AND workspace_id = ?"
  in
  (* reversed: equal fuzzy scores keep the order the search has always used *)
  { hit_docs    = List.rev docs
  ; hit_tags    = List.rev tags
  ; hit_sources = List.sort_uniq compare (List.map source_label sources)
  }

let search_filters store ~cache ~workspace ~source_label ~query =
  let candidates () =
    let now = Unix.gettimeofday () in
    match !cache with
    | Some (at, w, all) when w = workspace && now -. at < filter_cache_ttl -> all
    | _ ->
        let all = load_filter_candidates store ~workspace ~source_label in
        cache := Some (now, workspace, all);
        all
  in
  (* the [n] best matches, best first *)
  let top n candidates =
    candidates
    |> List.filter_map (fun x -> Option.map (fun score -> (score, x)) (fuzzy_score query x))
    |> List.sort (fun (a, _) (b, _) -> compare b a)
    |> List.filteri (fun i _ -> i < n)
    |> List.map snd
  in
  if String.trim query = "" then { hit_docs = []; hit_tags = []; hit_sources = [] }
  else begin
    let all = candidates () in
    { hit_docs = top 15 all.hit_docs; hit_tags = top 15 all.hit_tags; hit_sources = top 15 all.hit_sources }
  end

(* Names of the sources docs are in: for turning a label back into them. *)
let doc_source_names store =
  query store "SELECT DISTINCT source FROM workspace_docs WHERE source <> ''" (fun s -> text_col s 0)

(* --- Poster (feed posting queue) --- *)

(* A deleted workspace's items leave the feed at once and aren't posted;
   they are purged once its undo window has passed.  [live_doc d]: doc [d]
   is in a workspace not deleted; [live_synthesis]: so are a synthesis's. *)
let live_doc alias =
  Printf.sprintf "%s.workspace_id IN (SELECT id FROM workspaces WHERE deleted_at IS NULL)" alias

let live_synthesis =
  {|NOT EXISTS (SELECT 1 FROM json_each(s.source_doc_ids) j JOIN docs dd ON dd.id = j.value
                JOIN workspaces w ON w.id = dd.workspace_id WHERE w.deleted_at IS NOT NULL)|}

(* A workspace's next dweet to post: from its doc posted from least
   recently. *)
let dequeue_spread store ~workspace =
  query_one store ({|
    WITH last_posted AS (
      SELECT doc_id, MAX(posted_at) AS last_at
      FROM dweets WHERE status = 'posted'
      GROUP BY doc_id
    )
    SELECT d.id, d.content, d.tags, dc.file_name, d.created_at, d.diagram
    FROM dweets d
    JOIN docs dc ON dc.id = d.doc_id
    LEFT JOIN last_posted lp ON lp.doc_id = d.doc_id
    WHERE d.status = 'queued' AND dc.workspace_id = ? AND |} ^ live_doc "dc" ^ {|
    ORDER BY COALESCE(lp.last_at, 0) ASC, d.created_at ASC
    LIMIT 1|}) ~args:[ws workspace] dweet_of_cols

(* A workspace's queued dweets of docs that are done, doc by doc, each
   doc's in the order they were made. *)
let queued_of_done_docs store ~workspace =
  query store
    {|SELECT d.id, d.content, d.tags, dc.file_name, d.created_at, d.diagram
      FROM dweets d JOIN docs dc ON dc.id = d.doc_id
      WHERE d.status = 'queued' AND dc.status = 'done' AND dc.workspace_id = ?
      ORDER BY dc.id, d.created_at, d.id|}
    ~args:[ws workspace] dweet_of_cols

let mark_posted store id =
  let now = Unix.gettimeofday () in
  exec store "UPDATE dweets SET status='posted', posted_at=?, created_at=? WHERE id=?"
    ~args:[Float now; Float now; Int id]

(* A workspace's posted dweets, queued again: its feed starts over. *)
let reset_feed store ~workspace =
  exec store
    {|UPDATE dweets SET status='queued', posted_at=NULL
      WHERE status='posted' AND doc_id IN (SELECT id FROM docs WHERE workspace_id = ?)|}
    ~args:[ws workspace]

(* --- OCR text cache --- *)

let save_doc_text store (DocHash h) text method_ =
  exec store {|INSERT INTO doc_texts (doc_hash, text, method, cached_at)
               VALUES (?,?,?,?)
               ON CONFLICT(doc_hash) DO UPDATE SET
                 text=excluded.text, method=excluded.method, cached_at=excluded.cached_at|}
    ~args:[Text h; Text text; Text method_; Float (Unix.gettimeofday ())]

let get_doc_text store (DocHash h) =
  query_one store "SELECT text FROM doc_texts WHERE doc_hash = ? LIMIT 1" ~args:[Text h]
    (fun s -> text_col s 0)

let has_doc_text store (DocHash h) =
  exists store "SELECT 1 FROM doc_texts WHERE doc_hash = ?" ~args:[Text h]

(* --- OCR page accumulation (for fan-in coordination) --- *)

(* Returns true if the row was inserted (i.e. this page is new). *)
let save_page_text store doc_id page_n text =
  exec store "INSERT OR IGNORE INTO doc_pages (doc_id, page_n, text) VALUES (?,?,?)"
    ~args:[Int doc_id; Int page_n; Text text];
  changes store = 1

let get_page_texts store doc_id =
  query store "SELECT page_n, text FROM doc_pages WHERE doc_id = ? ORDER BY page_n"
    ~args:[Int doc_id] (fun s -> (int_col s 0, text_col s 1))

(* The texts of a doc's OCR'd pages from page 1 up to the first page not
   done yet.  A saved page never changes, so this only grows. *)
let leading_pages store doc_id =
  let rec take k = function
    | (n, t) :: rest when n = k -> t :: take (k + 1) rest
    | _ -> []
  in
  take 1 (get_page_texts store doc_id)

(* Pages joined with a page break (Cite.page_join), as long as the blank
   line it replaced: a scan read before keeps its offsets. *)
let join_pages = String.concat Cite.page_join

(* A doc's text, and whether it is complete: what extraction stored, or for
   a scan still being OCR'd, its leading pages.  Every reader of a doc's
   text goes through here, so a scan's POIs have their source while it is
   still being read. *)
let doc_text_so_far store ~doc_id hash =
  match get_doc_text store hash with
  | Some text -> Some (text, true)
  | None ->
    match leading_pages store doc_id with
    | []    -> None
    | pages -> Some (join_pages pages, false)

(* The POI with its source chunk, document name and id.  A POI's chunk lies
   in the text so far (see [Generate.settled_chunks]). *)
let get_poi_chunk store poi_id =
  match query_one store
    ({|SELECT |} ^ poi_cols ~t:"p." () ^ {|, p.chunk_idx, d.file_name, d.id, d.hash
      FROM pois p JOIN docs d ON d.id = p.doc_id
      WHERE p.id = ? LIMIT 1|}) ~args:[Int poi_id]
    (fun s -> (poi_of_cols s 0, int_col s 5, text_col s 6, int_col s 7, DocHash (text_col s 8)))
  with
  | None -> None
  | Some (poi, chunk_idx, name, doc_id, hash) ->
    Option.map (fun (text, _) ->
      let chunk =
        match List.nth_opt (Generate.chunk_spans text) chunk_idx with
        | Some span -> Generate.chunk_of text span
        | None -> text
      in
      (poi, chunk, name, doc_id))
      (doc_text_so_far store ~doc_id hash)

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
  workspace      : workspace_id;
}

type feed_item = {
  fi_type         : string;
  fi_id           : int;
  fi_content      : string;
  fi_tags         : string list;
  fi_source_doc   : string;
  fi_source_docs  : string list;
  fi_doc_ids      : int list;      (* dweet: its doc; synthesis: its source docs *)
  fi_sources      : string list;   (* names of the sources its docs are in (docs.source) *)
  fi_workspace    : workspace_id;
  fi_created_at   : float;         (* for posted dweets: when they were posted *)
  fi_diagram      : string option;
  fi_doc_position : float option;  (* 0.0–1.0 fraction through the doc; None for syntheses *)
  fi_fields       : (string * Field.value) list;   (* a dweet's point's fields *)
  fi_cite         : Cite.t option;                 (* and where it comes from *)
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
           (SELECT MAX(p2.chunk_idx)+1 FROM pois p2 WHERE p2.doc_id=p.doc_id) AS chunk_total,
           json_array(dc.source) AS sources, dc.workspace_id AS workspace, p.fields AS fields,
           p.quote AS quote, p.page AS page
    FROM dweets d JOIN docs dc ON dc.id=d.doc_id LEFT JOIN pois p ON p.id=d.poi_id|}

let feed_synth_select () =
  Printf.sprintf
    {|SELECT 'synthesis' AS type, s.id AS id, s.content AS content, s.tags AS tags,
             '' AS source_doc, %s AS source_docs, s.source_doc_ids AS doc_ids,
             s.created_at AS created_at, s.diagram AS diagram,
             NULL AS chunk_idx, NULL AS chunk_total,
             (SELECT json_group_array(DISTINCT dd.source)
                FROM json_each(s.source_doc_ids) j JOIN docs dd ON dd.id = j.value) AS sources,
             (SELECT dd.workspace_id FROM json_each(s.source_doc_ids) j
                JOIN docs dd ON dd.id = j.value LIMIT 1) AS workspace,
             NULL AS fields, NULL AS quote, NULL AS page
      FROM syntheses s|} (synth_doc_names "s")

let feed_fields stmt i =
  match Sqlite3.column stmt i with
  | Sqlite3.Data.TEXT t ->
      (match Yojson.Basic.from_string t with
       | json -> Field.values_of_json json
       | exception Yojson.Json_error _ -> [])
  | _ -> []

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
    fi_sources      = List.filter (( <> ) "") (tags_of_json (Sqlite3.column_text stmt 11));
    fi_created_at   = Sqlite3.column_double stmt 7;
    fi_diagram      = col_diagram           stmt 8;
    fi_doc_position = doc_position;
    fi_workspace    = WorkspaceId (Sqlite3.column_int stmt 12);
    fi_fields       = feed_fields stmt 13;
    fi_cite         = text_opt_col stmt 14 |> Option.map (fun quote -> { Cite.quote; page = int_opt_col stmt 15 });
  }

(* Posted items, newest first.  [cursor]:
   - [`Before c]: items older than c, newest first (paging back);
   - [`After c]:  items newer than c, OLDEST first (catching up in order);
   - [None]: from the newest, skipping [offset] (the web UI's paging). *)
let get_feed store ?cursor ?workspace ~limit ~offset ~item_type ~tags ~docs ?(sources = []) () =
  let placeholders xs = xs |> List.map (fun _ -> "?") |> String.concat ", " in
  (* " AND (c OR c ...)", one [clause] per item of [xs]; "" when none *)
  let any_of xs clause =
    if xs = [] then "" else " AND (" ^ String.concat " OR " (List.map (fun _ -> clause) xs) ^ ")"
  in
  let when_given present clause = if present then clause else "" in
  (* Each tag becomes a JOIN against the indexed junction table — O(log n)
     per tag instead of a full-scan json_each correlated subquery. *)
  let tag_joins item_type id_column =
    tags
    |> List.mapi (fun i _ ->
           Printf.sprintf "JOIN feed_tags ft%d ON ft%d.item_type='%s' AND ft%d.item_id=%s AND ft%d.tag=?"
             i i item_type i id_column i)
    |> String.concat " "
  in
  (* a synthesis matches when one of its docs does *)
  let in_synth_docs condition =
    Printf.sprintf {|EXISTS (SELECT 1 FROM json_each(s.source_doc_ids) j JOIN docs dd ON dd.id = j.value WHERE %s)|}
      condition
  in
  (* [sources]: source names; [workspace]: only items made in it *)
  let dweets =
    Printf.sprintf "%s %s WHERE d.status='posted' AND %s%s%s%s" feed_dweet_select (tag_joins "dweet" "d.id")
      (live_doc "dc")
      (any_of docs "dc.file_name LIKE ?")
      (when_given (sources <> []) (Printf.sprintf " AND dc.source IN (%s)" (placeholders sources)))
      (when_given (workspace <> None) " AND dc.workspace_id = ?")
  in
  let syntheses =
    Printf.sprintf "%s %s WHERE %s%s%s%s" (feed_synth_select ()) (tag_joins "synthesis" "s.id") live_synthesis
      (any_of docs (in_synth_docs "dd.file_name LIKE ?"))
      (when_given (sources <> []) (" AND " ^ in_synth_docs (Printf.sprintf "dd.source IN (%s)" (placeholders sources))))
      (when_given (workspace <> None) (" AND " ^ in_synth_docs "dd.workspace_id = ?"))
  in
  let parts =
    match item_type with
    | Some "dweet" -> [ dweets ]
    | Some "synthesis" -> [ syntheses ]
    | _ -> [ dweets; syntheses ]
  in
  let where, order =
    match cursor with
    | None -> ("", "DESC")
    | Some (`Before _) -> (" WHERE (created_at, type, id) < (?, ?, ?)", "DESC")
    | Some (`After _) -> (" WHERE (created_at, type, id) > (?, ?, ?)", "ASC")
  in
  let order_by = Printf.sprintf " ORDER BY created_at %s, type %s, id %s" order order order in
  (* Each part (dweets, syntheses) is cut to its first [offset + limit]
     items in feed order before they are merged: the page is among them,
     and each part walks its time index and stops, so the costlier
     columns are computed for those rows only, not the whole feed.
     Within a part [type] is one value: ordering by it there too would
     stop SQLite from using the index. *)
  let part_order_by = Printf.sprintf " ORDER BY created_at %s, id %s" order order in
  let cut sql = Printf.sprintf "SELECT * FROM (SELECT * FROM (%s)%s%s LIMIT ?)" sql where part_order_by in
  let sql =
    Printf.sprintf "SELECT * FROM (%s)%s LIMIT ? OFFSET ?" (String.concat " UNION ALL " (List.map cut parts)) order_by
  in
  let filter_args =
    List.map (fun t -> Text (String.lowercase_ascii t)) tags
    @ List.map (fun d -> Text ("%" ^ d ^ "%")) docs
    @ List.map (fun s -> Text s) sources
    @ Option.to_list (Option.map ws workspace)
  in
  let cursor_args =
    match cursor with
    | Some (`Before (t, ty, id) | `After (t, ty, id)) -> [ Float t; Text ty; Int id ]
    | None -> []
  in
  let part_args = filter_args @ cursor_args @ [ Int (offset + limit) ] in
  query store sql feed_item_of_row ~args:(List.concat_map (fun _ -> part_args) parts @ [ Int limit; Int offset ])

let random_feed_item ?workspace store =
  let in_ws = match workspace with Some _ -> " WHERE workspace = ?" | None -> "" in
  query_one store
    (Printf.sprintf "SELECT * FROM (%s WHERE d.status = 'posted' AND %s UNION ALL %s WHERE %s)%s ORDER BY RANDOM() LIMIT 1"
       feed_dweet_select (live_doc "dc") (feed_synth_select ()) live_synthesis in_ws)
    ~args:(match workspace with Some w -> [ws w] | None -> [])
    feed_item_of_row

let get_item_by_id store id item_type =
  let sql = match item_type with
    | "synthesis" -> feed_synth_select () ^ " WHERE s.id = ? AND " ^ live_synthesis ^ " LIMIT 1"
    | _           -> feed_dweet_select ^ " WHERE d.id = ? AND d.status = 'posted' AND " ^ live_doc "dc" ^ " LIMIT 1"
  in
  query_one store sql ~args:[Int id] feed_item_of_row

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
  docs_by_source : ((workspace_id * string) * int) list;   (* (workspace, source name) -> docs not removed *)
}

let empty_stats =
  { doc_total      = 0
  ; doc_processing = 0
  ; doc_done       = 0
  ; doc_failed     = 0
  ; doc_removed    = 0
  ; task_pending   = 0
  ; task_running   = 0
  ; task_done      = 0
  ; task_failed    = 0
  ; poi_count      = 0
  ; dweet_queued   = 0
  ; dweet_posted   = 0
  ; dweet_flagged  = 0
  ; synth_count    = 0
  ; docs_by_source = []
  }

let docs_by_source store =
  query store
    {|SELECT workspace_id, source, COUNT(*) FROM workspace_docs WHERE status <> 'removed'
      GROUP BY workspace_id, source ORDER BY workspace_id, source|}
    (fun s -> ((WorkspaceId (int_col s 0), text_col s 1), int_col s 2))

(* The numbers of the whole instance, or of one workspace's docs and all
   made from them.  ?1 is the workspace, or NULL for every one. *)
let stats_of ?workspace store =
  (* one scan per table.  For a workspace, a row counts when its doc is one
     of the workspace's ([mine], an id set the indexes serve); for the
     instance, every row does. *)
  let within col = match workspace with Some _ -> col ^ " IN mine" | None -> "1" in
  let sql = Printf.sprintf {|WITH
    mine AS (SELECT id FROM workspace_docs WHERE workspace_id = ?),
    dc AS (SELECT
      COUNT(*) AS total,
      SUM(CASE WHEN status='processing' THEN 1 ELSE 0 END) AS processing,
      SUM(CASE WHEN status='done'       THEN 1 ELSE 0 END) AS done_,
      SUM(CASE WHEN status='failed'     THEN 1 ELSE 0 END) AS failed_,
      SUM(CASE WHEN status='removed'    THEN 1 ELSE 0 END) AS removed_
      FROM workspace_docs WHERE %s),
    tc AS (SELECT
      SUM(CASE WHEN status='pending' THEN 1 ELSE 0 END) AS pending,
      SUM(CASE WHEN status='running' THEN 1 ELSE 0 END) AS running,
      SUM(CASE WHEN status='done'    THEN 1 ELSE 0 END) AS done_,
      SUM(CASE WHEN status='failed'  THEN 1 ELSE 0 END) AS failed_
      FROM tasks WHERE %s),
    pc AS (SELECT COUNT(*) AS cnt FROM pois WHERE %s),
    dw AS (SELECT
      SUM(CASE WHEN status='queued'  THEN 1 ELSE 0 END) AS queued,
      SUM(CASE WHEN status='posted'  THEN 1 ELSE 0 END) AS posted,
      SUM(CASE WHEN status='flagged' THEN 1 ELSE 0 END) AS flagged
      FROM dweets WHERE %s),
    sc AS (SELECT COUNT(*) AS cnt FROM syntheses s WHERE %s)
  SELECT
    dc.total,    dc.processing, dc.done_,   dc.failed_,
    tc.pending,  tc.running,    tc.done_,   tc.failed_,
    pc.cnt,
    dw.queued,   dw.posted,     dw.flagged,
    sc.cnt,
    dc.removed_
  FROM dc, tc, pc, dw, sc|}
    (within "id") (within "doc_id") (within "doc_id") (within "doc_id")
    (match workspace with
     | Some _ -> "EXISTS (SELECT 1 FROM json_each(s.source_doc_ids) j WHERE j.value IN mine)"
     | None -> "1")
  in
  let row s =
    { doc_total      = int_col s 0
    ; doc_processing = int_col s 1
    ; doc_done       = int_col s 2
    ; doc_failed     = int_col s 3
    ; task_pending   = int_col s 4
    ; task_running   = int_col s 5
    ; task_done      = int_col s 6
    ; task_failed    = int_col s 7
    ; poi_count      = int_col s 8
    ; dweet_queued   = int_col s 9
    ; dweet_posted   = int_col s 10
    ; dweet_flagged  = int_col s 11
    ; synth_count    = int_col s 12
    ; doc_removed    = int_col s 13
    ; docs_by_source = []
    }
  in
  let args = [ (match workspace with Some w -> ws w | None -> Int 0) ] in
  let stats = Option.value ~default:empty_stats (query_one store sql ~args row) in
  { stats with docs_by_source = docs_by_source store }

let get_stats store = stats_of store
let get_workspace_stats store w = stats_of ~workspace:w store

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
    FROM workspace_docs d
    LEFT JOIN tasks  t  ON t.doc_id  = d.id AND t.status = 'done'
    LEFT JOIN totals tt ON tt.doc_id = d.id
    GROUP BY d.id, d.file_name, t.kind
    ORDER BY COALESCE(tt.total, 0) DESC, d.id, t.kind
  |} in
  (* rows come doc by doc, each doc's kinds together: one leaderboard row
     per doc, its kinds in order (a doc with no done task has one row with
     no kind) *)
  let add rows (doc_id, name, kind, n) =
    let kinds = if kind = "" then [] else [ (kind, n) ] in
    match rows with
    | current :: rest when current.lb_doc_id = doc_id ->
        { current with lb_kinds = current.lb_kinds @ kinds; lb_total = current.lb_total + (if kind = "" then 0 else n) }
        :: rest
    | _ ->
        { lb_doc_id = doc_id; lb_name = name; lb_total = (if kind = "" then 0 else n); lb_kinds = kinds } :: rows
  in
  query store sql (fun s -> (int_col s 0, text_col s 1, text_col s 2, int_col s 3))
  |> List.fold_left add []
  |> List.rev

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
        FROM tasks WHERE @DOC_WORK@ GROUP BY doc_id
      ),
      active_kind AS MATERIALIZED (
        SELECT doc_id, kind FROM (
          SELECT doc_id, kind,
            ROW_NUMBER() OVER (
              PARTITION BY doc_id ORDER BY
                CASE status WHEN 'running' THEN 0 ELSE 1 END,
                @STAGE_CASE@, id
            ) AS rn
          FROM tasks WHERE status IN ('pending','running') AND @DOC_WORK@
        ) WHERE rn = 1
      ),
      priority_agg AS MATERIALIZED (
        SELECT doc_id,
          MIN(@DISPLAY_CASE@) AS queue_priority
        FROM tasks WHERE status IN ('pending','running') AND @DOC_WORK@ GROUP BY doc_id
      ),
      pending_kinds AS MATERIALIZED (
        SELECT doc_id,
          '[' || GROUP_CONCAT(json_object('k', kind, 'n', cnt)) || ']' AS pending_kinds
        FROM (
          SELECT doc_id, kind, COUNT(*) AS cnt FROM tasks
          WHERE status IN ('pending','running') AND @DOC_WORK@ GROUP BY doc_id, kind
        ) GROUP BY doc_id
      ),
      poi_counts AS MATERIALIZED (
        SELECT doc_id, COUNT(*) AS poi_count FROM pois GROUP BY doc_id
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
      d.boost,
      d.workspace_id
    FROM workspace_docs d
    LEFT JOIN task_agg     ta ON ta.doc_id    = d.id
    LEFT JOIN active_kind  ak ON ak.doc_id    = d.id
    LEFT JOIN priority_agg pa ON pa.doc_id    = d.id
    LEFT JOIN pending_kinds pk ON pk.doc_id   = d.id
    LEFT JOIN poi_counts    pc ON pc.doc_id    = d.id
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
         (Task.sql_case ~column:"kind" ~default:2 Task.display_priority)
    |> Str.global_replace (Str.regexp_string "@DOC_WORK@") doc_work in
  let pending_kind json =
    let open Yojson.Basic.Util in
    try Some (json |> member "k" |> to_string, json |> member "n" |> to_int) with _ -> None
  in
  let pending_kinds text =
    try Yojson.Basic.from_string text |> Yojson.Basic.Util.to_list |> List.filter_map pending_kind with _ -> []
  in
  let row s =
    { doc_id         = int_col s 0
    ; file_name      = text_col s 1
    ; doc_status     = Doc_status.of_string (text_col s 2)
    ; active_kind    = text_col s 3
    ; pending        = int_col s 4
    ; running        = int_col s 5
    ; done_count     = int_col s 6
    ; failed         = int_col s 7
    ; poi_count      = int_col s 8
    ; dweet_count    = int_col s 9
    ; queue_priority = int_col s 10
    ; pending_kinds  = pending_kinds (text_col s 11)
    ; error          = text_col s 12
    ; updated_at     = float_col s 13
    ; source         = text_col s 14
    ; boost          = Boost.of_int (int_col s 15)
    ; workspace      = WorkspaceId (int_col s 16)
    }
  in
  query store sql row
