open Types
open Util

(* In-memory cache for the three expensive status queries.
   Refreshed every 2 s by a background fiber so HTTP handlers never wait. *)
type status_cache = {
  mutable jobs        : Store.doc_status_row list;
  mutable stats_data  : Store.stats;
  mutable leaderboard : Store.leaderboard_row list;
}

let make_status_cache () = {
  jobs        = [];
  stats_data  = Store.empty_stats;
  leaderboard = [];
}

(* SSE fan-out.  Each subscriber has a bounded queue drained by its own
   connection fiber.  [broadcast] must never block — it runs on pipeline
   runners, the poster and the status loop — so a subscriber whose queue is
   full (a client that stopped reading) is dropped and its connection shut
   down; browsers' EventSource reconnects on its own. *)
type event = {
  cursor : Store.Cursor.t option;   (* feed items: the SSE event id *)
  data   : string;
}

type subscriber = {
  queue : event Eio.Stream.t;
  close : unit -> unit;
}

type broker = {
  mutable subs : subscriber list;
  mutex        : Eio.Mutex.t;
}

let subscriber_capacity = 64

let make_broker () = { subs = []; mutex = Eio.Mutex.create () }

let subscribe broker sub =
  with_mutex broker.mutex (fun () -> broker.subs <- sub :: broker.subs)

let unsubscribe broker sub =
  with_mutex broker.mutex (fun () ->
    broker.subs <- List.filter (fun s -> s != sub) broker.subs)

let broadcast ?cursor broker data =
  let msg = { cursor; data } in
  let stalled = with_mutex broker.mutex (fun () ->
    let ok, stalled = List.partition (fun s ->
      Eio.Stream.length s.queue < subscriber_capacity) broker.subs in
    (* below capacity, so [add] returns immediately *)
    List.iter (fun s -> Eio.Stream.add s.queue msg) ok;
    broker.subs <- ok;
    stalled) in
  List.iter (fun s -> s.close ()) stalled

(* Background loop: runs the heavy queries in a systhread (doesn't block
   the Eio event loop) and updates the cache.  One systhread at a time —
   the previous refresh must finish before the next sleep completes. *)
let run_status_refresh ~env ~store ~status_cache ~broker =
  let clock = Eio.Stdenv.clock env in
  let refresh () =
    try
      let snap = Eio_unix.run_in_systhread (fun () ->
        let j = Store.get_pipeline_status store in
        let s = Store.get_stats           store in
        let l = Store.get_leaderboard     store in
        (j, s, l))
      in
      let (j, s, l) = snap in
      status_cache.jobs        <- j;
      status_cache.stats_data  <- s;
      status_cache.leaderboard <- l;
      broadcast broker {|{"type":"status"}|}
    with exn ->
      Printf.eprintf "status refresh: %s\n%!" (Printexc.to_string exn)
  in
  let rec loop () = refresh (); Eio.Time.sleep clock 2.0; loop () in
  loop ()

(* --- Auth middleware --- *)

let get_cookie (req : Http_server.request) name =
  match List.assoc_opt "cookie" req.headers with
  | None -> None
  | Some v ->
    String.split_on_char ';' v
    |> List.find_map (fun s ->
       let s = String.trim s in
       match String.index_opt s '=' with
       | None -> None
       | Some i ->
         let k = String.trim (String.sub s 0 i) in
         let v = String.sub s (i+1) (String.length s - i - 1) in
         if k = name then Some (String.trim v) else None)

let ct_equal a b =
  let n = String.length a in
  if String.length b <> n then false
  else
    let r = ref 0 in
    String.iteri (fun i c -> r := !r lor (Char.code c lxor Char.code b.[i])) a;
    !r = 0

let bearer_token (req : Http_server.request) =
  match List.assoc_opt "authorization" req.headers with
  | Some v when String.length v > 7
             && String.lowercase_ascii (String.sub v 0 7) = "bearer " ->
    Some (String.trim (String.sub v 7 (String.length v - 7)))
  | _ -> None

(* Behind a TLS-terminating proxy the cookie must be Secure. *)
let cookie_attrs (req : Http_server.request) =
  "HttpOnly; Path=/; SameSite=Strict"
  ^ (match List.assoc_opt "x-forwarded-proto" req.headers with
     | Some p when String.lowercase_ascii (String.trim p) = "https" -> "; Secure"
     | _ -> "")

(* Admin access.  The admin page and API need a login session (a cookie, for
   the web UI) or an API token (Authorization: Bearer, for bots); nothing is
   open by default.

   The password is given with --admin-password, or else set once from the
   web UI and kept, hashed, in the database.  Until it is set, /admin asks
   for one together with a setup code printed in the server's log, so only
   someone who can read the log can claim the instance.  Login and setup
   attempts are serialised and each failure costs a second, capping
   guessing at ~1/s.  Sessions expire after [ttl] and end on logout. *)
module Auth = struct
  type t = {
    store              : Store.t;
    mutable hash       : string option;   (* None: no password yet *)
    setup_code         : string;
    api_tokens         : string list;
    sessions           : (string, float) Hashtbl.t;   (* token -> expiry (unix time) *)
    lock               : Eio.Mutex.t;
  }

  let ttl           = 24. *. 3600.
  let iterations    = 200_000
  let setting       = "admin_password"
  let min_length    = 8

  (* "pbkdf2-sha256$<iterations>$<salt>$<hash>" *)
  let hash_password password =
    let salt = Util.random_hex 16 in
    Printf.sprintf "pbkdf2-sha256$%d$%s$%s" iterations salt
      (Util.pbkdf2_sha256 ~password ~salt ~iterations)

  let matches stored password =
    match String.split_on_char '$' stored with
    | ["pbkdf2-sha256"; n; salt; hash] ->
      (match int_of_string_opt n with
       | Some iterations -> ct_equal hash (Util.pbkdf2_sha256 ~password ~salt ~iterations)
       | None -> false)
    | _ -> false

  let create ~store ~password ~api_tokens =
    { store; api_tokens;
      hash = (if password <> "" then Some (hash_password password)
              else Store.get_setting store setting);
      setup_code = Util.random_hex 6;
      sessions = Hashtbl.create 8; lock = Eio.Mutex.create () }

  let has_password t = t.hash <> None

  let start_session t =
    let now = Unix.gettimeofday () in
    Hashtbl.filter_map_inplace (fun _ exp -> if exp > now then Some exp else None) t.sessions;
    let token = Util.random_hex 32 in
    Hashtbl.replace t.sessions token (now +. ttl);
    token

  let end_session t token = Hashtbl.remove t.sessions token

  let authed t (req : Http_server.request) =
    (match get_cookie req "authId" with
     | Some token ->
       (match Hashtbl.find_opt t.sessions token with
        | Some exp -> exp > Unix.gettimeofday ()
        | None     -> false)
     | None -> false) ||
    (match bearer_token req with
     | Some token -> List.exists (ct_equal token) t.api_tokens
     | None       -> false)

  (* Run [attempt] under the lock, then [commit] its result, still under
     the lock; a failure costs a second.  Hashing runs in a system thread,
     so other requests are served meanwhile. *)
  let guarded ~clock ?(commit = ignore) t attempt =
    with_mutex t.lock (fun () ->
      let r = Eio_unix.run_in_systhread attempt in
      (match r with Ok v -> commit v | Error _ -> Eio.Time.sleep clock 1.0);
      r)

  let login ~clock t password =
    match t.hash with
    | None -> Error `No_password
    | Some stored ->
      guarded ~clock t (fun () -> if matches stored password then Ok () else Error `Wrong)

  let setup ~clock t ~code ~password ~confirm =
    guarded ~clock t
      ~commit:(fun hash -> Store.set_setting t.store setting hash; t.hash <- Some hash)
      (fun () ->
        if t.hash <> None then Error `Already_set
        else if not (ct_equal code t.setup_code) then Error `Code
        else if String.length password < min_length then Error `Short
        else if password <> confirm then Error `Mismatch
        else Ok (hash_password password))
    |> Result.map ignore
end

type ctx = {
  store        : Store.t;
  broker       : broker;
  filter_cache : (float * string list * string list) option ref;
  status_cache : status_cache;
  ctl          : Types.pipeline_control;
  get_logs     : unit -> log_entry list;
  post_now     : unit -> bool;
  serve_mode   : bool;
  web_dir      : string option;   (* None: the copy built into the binary *)
  auth         : Auth.t;
  sources      : Source.t list;   (* watched since startup: the ones taking uploads *)
  data_dir     : string;
}

let form_fields (req : Http_server.request) =
  String.split_on_char '&' req.body
  |> List.filter_map (fun s ->
     match String.index_opt s '=' with
     | None -> None
     | Some i ->
       Some (Http_server.url_decode (String.sub s 0 i),
             Http_server.url_decode (String.sub s (i+1) (String.length s - i - 1))))

let field fields k = Option.value ~default:"" (List.assoc_opt k fields)

let with_session (auth : Auth.t) flow req =
  Http_server.write_response flow 302 ""
    ~headers:[ "Location",   "/admin"
             ; "Set-Cookie", Printf.sprintf "authId=%s; %s" (Auth.start_session auth) (cookie_attrs req) ]

let handle_login ~env (auth : Auth.t) flow (req : Http_server.request) =
  let password = field (form_fields req) "password" in
  match Auth.login ~clock:(Eio.Stdenv.clock env) auth password with
  | Ok ()               -> with_session auth flow req
  | Error `No_password  -> Http_server.write_redirect flow "/setup"
  | Error `Wrong        -> Http_server.write_redirect flow "/login?error=1"

let handle_setup ~env (auth : Auth.t) flow (req : Http_server.request) =
  let f = form_fields req in
  match Auth.setup ~clock:(Eio.Stdenv.clock env) auth
          ~code:(String.trim (field f "code")) ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok ()               -> with_session auth flow req
  | Error `Already_set  -> Http_server.write_redirect flow "/login"
  | Error `Code         -> Http_server.write_redirect flow "/setup?error=code"
  | Error `Short        -> Http_server.write_redirect flow "/setup?error=short"
  | Error `Mismatch     -> Http_server.write_redirect flow "/setup?error=mismatch"

let handle_logout (auth : Auth.t) flow (req : Http_server.request) =
  Option.iter (Auth.end_session auth) (get_cookie req "authId");
  Http_server.write_response flow 302 ""
    ~headers:[ "Location",   "/"
             ; "Set-Cookie", "authId=; HttpOnly; Path=/; Max-Age=0" ]

let dweet_to_json (d : dweet) =
  let fields = [
    ("id",         `Int    d.id);
    ("content",    `String d.content);
    ("tags",       `List (List.map (fun s -> `String s) d.tags));
    ("source_doc", `String d.source_doc);
    ("created_at", `Float  d.created_at);
  ] in
  let fields = match d.diagram with
    | None   -> fields
    | Some s -> fields @ [("diagram", `String s)]
  in
  `Assoc fields |> Yojson.Basic.to_string

(* --- Feed items: one JSON shape for /api/feed, /api/item, /api/random and
   the /api/stream events.  [cursor] marks the item's place in publishing
   order: pass it back as ?before= / ?after= on /api/feed, and it is the SSE
   event id on /api/stream (so Last-Event-ID resumes there). *)
let feed_item_to_json (fi : Store.feed_item) =
  let base = [
    ("type",       `String fi.fi_type);
    ("id",         `Int    fi.fi_id);
    ("cursor",     `String (Store.Cursor.(to_string (of_item fi))));
    ("content",    `String fi.fi_content);
    ("tags",       `List (List.map (fun t -> `String t) fi.fi_tags));
    ("created_at", `Float  fi.fi_created_at);
  ] in
  let base =
    if fi.fi_type = "dweet" then
      base @ [("source_doc", `String fi.fi_source_doc);
              ("doc_id",     match fi.fi_doc_ids with d :: _ -> `Int d | [] -> `Null)]
    else
      base @ [("source_docs", `List (List.map (fun d -> `String d) fi.fi_source_docs));
              ("doc_ids",     `List (List.map (fun d -> `Int d) fi.fi_doc_ids))]
  in
  let base = match fi.fi_diagram with
    | None   -> base
    | Some d -> base @ [("diagram", `String d)]
  in
  let base = match fi.fi_doc_position with
    | None   -> base
    | Some p -> base @ [("doc_position", `Float p)]
  in
  `Assoc base |> Yojson.Basic.to_string

(* Announce a newly published item (a dweet just posted, a synthesis just
   saved).  Read back from the DB so the event carries the same fields — and
   the same cursor — as the feed. *)
let broadcast_item broker store ~item_type id =
  match Store.get_item_by_id store id item_type with
  | Some fi -> broadcast ~cursor:(Store.Cursor.of_item fi) broker (feed_item_to_json fi)
  | None    -> ()

(* SSE: occupies this fiber (already forked by http_server), blocks until
   the client disconnects.  Feed items are sent with their cursor as the
   event id.  A client reconnecting with Last-Event-ID first gets everything
   published after that item (replayed from the DB), then live events; it is
   subscribed before the replay so nothing published meanwhile is lost, and
   live events the replay already covered are skipped. *)
let replay_batch = 100

let handle_sse ~store broker flow (req : Http_server.request) =
  let resume = Option.bind (List.assoc_opt "last-event-id" req.headers)
                 (fun s -> Store.Cursor.of_string (String.trim s)) in
  let headers =
    "HTTP/1.1 200 OK\r\n" ^
    "Content-Type: text/event-stream\r\n" ^
    "Cache-Control: no-cache\r\n" ^
    "Connection: keep-alive\r\n\r\n"
  in
  let sub = {
    queue = Eio.Stream.create subscriber_capacity;
    (* shutting the socket down makes a write stuck on a dead client fail *)
    close = (fun () -> try Eio.Flow.shutdown flow `All with _ -> ());
  } in
  subscribe broker sub;
  Fun.protect
    ~finally:(fun () -> unsubscribe broker sub)
    (fun () ->
      Eio.Buf_write.with_flow flow (fun bw ->
        let send (ev : event) =
          Option.iter (fun c ->
            Eio.Buf_write.printf bw "id: %s\n" (Store.Cursor.to_string c)) ev.cursor;
          Eio.Buf_write.printf bw "data: %s\n\n" ev.data;
          Eio.Buf_write.flush bw
        in
        Eio.Buf_write.string bw headers;
        send { cursor = None; data = {|{"type":"status"}|} };
        (* replay what was published after the client's last event *)
        let rec replay after =
          let items = Store.get_feed store ~cursor:(`After after) ~limit:replay_batch
                        ~offset:0 ~item_type:None ~tags:[] ~docs:[] () in
          List.iter (fun fi ->
            send { cursor = Some (Store.Cursor.of_item fi); data = feed_item_to_json fi }) items;
          match List.rev items with
          | last :: _ when List.length items = replay_batch -> replay (Store.Cursor.of_item last)
          | last :: _ -> Store.Cursor.of_item last
          | [] -> after
        in
        let seen = Option.map replay resume in
        while true do
          let ev = Eio.Stream.take sub.queue in
          match ev.cursor, seen with
          | Some c, Some last when Store.Cursor.compare c last <= 0 -> ()
          | _ -> send ev
        done
      )
    )

let handle_dweets ~store flow (req : Http_server.request) =
  let get_int key def =
    match List.assoc_opt key req.query with
    | Some s -> (try int_of_string s with _ -> def)
    | None   -> def
  in
  let limit  = get_int "limit"  20 in
  let offset = get_int "offset"  0 in
  let dweets = Store.recent_dweets ~limit ~offset store in
  let json =
    `List (List.map (fun d -> Yojson.Basic.from_string (dweet_to_json d)) dweets)
    |> Yojson.Basic.to_string
  in
  Http_server.write_json flow 200 json

let doc_status_to_json ~llm_active (r : Store.doc_status_row) =
  `Assoc [
    ("doc_id",         `Int    r.doc_id);
    ("file_name",      `String r.file_name);
    ("source",         `String r.source);
    ("doc_status",     `String (Doc_status.to_string r.doc_status));
    ("active_kind",    `String r.active_kind);
    ("pending",        `Int    r.pending);
    ("running",        `Int    r.running);
    ("done",           `Int    r.done_count);
    ("failed",         `Int    r.failed);
    ("poi_count",      `Int    r.poi_count);
    ("dweet_count",    `Int    r.dweet_count);
    ("queue_priority", `Int    r.queue_priority);
    ("boost",          `String (Boost.to_string r.boost));
    ("llm_active",     `Bool   llm_active);
    ("pending_kinds",  `List (List.map (fun (k, n) ->
       `Assoc [("k", `String k); ("n", `Int n)]) r.pending_kinds));
    ("error",          `String r.error);
    ("updated_at",     `Float  r.updated_at);
  ] |> Yojson.Basic.to_string

(* Configured sources with their docs; in serve mode (nothing watched) the
   sources the docs came from. *)
let sources_json ~(source_status : source_status list) (s : Store.stats) =
  let docs name = Option.value ~default:0 (List.assoc_opt name s.docs_by_source) in
  match source_status with
  | [] ->
    List.filter_map (fun (name, n) ->
      if name = "" then None
      else Some (`Assoc [("name", `String name); ("docs", `Int n); ("watched", `Bool false)]))
      s.docs_by_source
  | l ->
    List.map (fun st -> `Assoc [
      ("name",     `String st.src_name);
      ("docs",     `Int (docs st.src_name));
      ("watched",  `Bool true);
      ("interval", `Float st.src_interval);
      ("keeps",    `Bool st.src_keeps);
      ("entries",  `Int st.src_entries);
      ("last_ok",  `Float st.src_last_ok);
      ("error",    `String st.src_error);
    ]) l

let handle_stats ~status_cache ~llm_status ~source_status flow =
  let s = status_cache.stats_data in
  let json = `Assoc [
    ("doc_total",      `Int s.doc_total);
    ("doc_processing", `Int s.doc_processing);
    ("doc_done",       `Int s.doc_done);
    ("doc_failed",     `Int s.doc_failed);
    ("doc_removed",    `Int s.doc_removed);
    ("task_pending",   `Int s.task_pending);
    ("task_running",   `Int s.task_running);
    ("task_done",      `Int s.task_done);
    ("task_failed",    `Int s.task_failed);
    ("poi_count",      `Int s.poi_count);
    ("dweet_queued",   `Int s.dweet_queued);
    ("dweet_posted",   `Int s.dweet_posted);
    ("dweet_flagged",  `Int s.dweet_flagged);
    ("synth_count",    `Int s.synth_count);
    ("llm_backends",   `List (List.map (fun (url, state) ->
       `Assoc [("url", `String url); ("state", `String state)]) !llm_status));
    ("sources",        `List (sources_json ~source_status:!source_status s));
  ] |> Yojson.Basic.to_string in
  Http_server.write_json flow 200 json

let handle_jobs ~status_cache ~llm_active_docs ~serve_mode flow =
  let rows = status_cache.jobs in
  let active = !llm_active_docs in
  let jobs =
    `List (List.map (fun r ->
      let llm_active = List.mem r.Store.doc_id active in
      Yojson.Basic.from_string (doc_status_to_json ~llm_active r)) rows)
  in
  let json = `Assoc [("serve_mode", `Bool serve_mode); ("jobs", jobs)]
             |> Yojson.Basic.to_string in
  Http_server.write_json flow 200 json

let synthesis_to_json (s : Types.synthesis) =
  let fields = [
    ("id",          `Int    s.id);
    ("content",     `String s.content);
    ("tags",        `List (List.map (fun t -> `String t) s.tags));
    ("source_pois", `List (List.map (fun i -> `Int i) s.source_pois));
    ("source_docs", `List (List.map (fun d -> `String d) s.source_docs));
    ("created_at",  `Float  s.created_at);
  ] in
  let fields = match s.diagram with
    | None   -> fields
    | Some d -> fields @ [("diagram", `String d)]
  in
  `Assoc fields |> Yojson.Basic.to_string

let handle_syntheses ~store flow (req : Http_server.request) =
  let get_int key def =
    match List.assoc_opt key req.query with
    | Some s -> (try int_of_string s with _ -> def)
    | None   -> def
  in
  let limit  = get_int "limit"  20 in
  let offset = get_int "offset"  0 in
  let rows   = Store.recent_syntheses ~limit ~offset store in
  let json =
    `List (List.map (fun s -> Yojson.Basic.from_string (synthesis_to_json s)) rows)
    |> Yojson.Basic.to_string
  in
  Http_server.write_json flow 200 json

let bad_request flow msg =
  Http_server.write_json flow 400
    (`Assoc [("error", `String msg)] |> Yojson.Basic.to_string)

let max_page = 100

(* GET /api/feed — newest first, [limit] (≤ 100) per page.
   Paging: ?offset=N (web UI), or ?before=<cursor> for older items, or
   ?after=<cursor> for items published since, oldest first (bots catching
   up).  Filters: type=dweet|synthesis, tags=a,b, docs=name,... *)
let handle_feed ~store flow (req : Http_server.request) =
  let q k = List.assoc_opt k req.query in
  let int_param k def = match q k with
    | None   -> Ok def
    | Some v -> (match int_of_string_opt v with
        | Some n when n >= 0 -> Ok n
        | _ -> Error (Printf.sprintf "%s must be a non-negative integer" k))
  in
  let cursor_param k = match q k with
    | None   -> Ok None
    | Some v -> (match Store.Cursor.of_string v with
        | Some c -> Ok (Some c)
        | None   -> Error (Printf.sprintf "%s is not a valid cursor" k))
  in
  let split_csv = function
    | None   -> []
    | Some s ->
      String.split_on_char ',' s
      |> List.map String.trim
      |> List.filter (fun s -> s <> "")
  in
  match int_param "limit" 20, int_param "offset" 0, cursor_param "before", cursor_param "after", q "type" with
  | Error e, _, _, _, _ | _, Error e, _, _, _ | _, _, Error e, _, _ | _, _, _, Error e, _ ->
    bad_request flow e
  | _, _, _, _, Some t when t <> "dweet" && t <> "synthesis" ->
    bad_request flow "type must be dweet or synthesis"
  | _, _, Ok (Some _), Ok (Some _), _ -> bad_request flow "use either before or after, not both"
  | Ok limit, Ok offset, Ok before, Ok after, item_type ->
    let cursor = match before, after with
      | Some c, _ -> Some (`Before c)
      | _, Some c -> Some (`After c)
      | None, None -> None
    in
    let items = Store.get_feed store ?cursor ~limit:(min limit max_page)
                  ~offset:(if cursor = None then offset else 0)
                  ~item_type ~tags:(split_csv (q "tags")) ~docs:(split_csv (q "docs")) () in
    Http_server.write_json flow 200
      ("[" ^ String.concat "," (List.map feed_item_to_json items) ^ "]")

let send_command (c : ctx) flow cmd =
  if c.serve_mode then
    Http_server.write_json flow 409 {|{"error":"pipeline not running (serve mode)"}|}
  else begin
    Eio.Stream.add c.ctl.commands cmd;
    Http_server.write_json flow 200 {|{"ok":true}|}
  end

let doc_id_param (req : Http_server.request) =
  match List.assoc_opt "id" req.query with
  | Some s -> (match int_of_string_opt s with Some n when n > 0 -> Some n | _ -> None)
  | None   -> None

(* bump / drop / reset-boost.  docs.boost is the one record of it: stored
   here, mirrored into the cached job rows so the UI sees it before the next
   refresh, and sent to the pipeline for its queue. *)
let handle_boost (c : ctx) flow req (b : Boost.t) =
  match doc_id_param req with
  | None -> Http_server.write_json flow 400 {|{"error":"missing id"}|}
  | Some _ when c.serve_mode ->
    Http_server.write_json flow 409 {|{"error":"pipeline not running (serve mode)"}|}
  | Some doc_id ->
    Store.set_doc_boost c.store doc_id b;
    c.status_cache.jobs <- List.map (fun (r : Store.doc_status_row) ->
      if r.doc_id = doc_id then { r with boost = b } else r) c.status_cache.jobs;
    send_command c flow (Types.Set_boost (doc_id, b))

(* POST /api/retry?id=<doc_id> requeues that doc's dead-lettered tasks;
   without id, every failed task is requeued. *)
let handle_retry (c : ctx) flow (req : Http_server.request) =
  match List.assoc_opt "id" req.query, doc_id_param req with
  | None, _           -> send_command c flow (Types.Retry_failed None)
  | Some _, Some id   -> send_command c flow (Types.Retry_failed (Some id))
  | Some _, None      -> Http_server.write_json flow 400 {|{"error":"bad id"}|}

(* --- Sources --- *)

let max_upload = 1 lsl 30   (* 1 GiB *)

let json_error flow status msg =
  Http_server.write_json flow status (Yojson.Basic.to_string (`Assoc [("error", `String msg)]))

(* PUT /api/sources/upload?source=NAME&file=FILE_NAME, the file as the body
   (streamed to its destination, never held in memory).  The watcher picks
   the file up on its source's next listing. *)
let handle_upload (c : ctx) flow (req : Http_server.request) =
  let q k = Option.value ~default:"" (List.assoc_opt k req.query) in
  match List.find_opt (fun (src : Source.t) -> src.name = q "source") c.sources with
  | None -> json_error flow 404 "no such source"
  | Some { upload = None; _ } -> json_error flow 400 "this source takes no uploads"
  | Some { upload = Some upload; _ } ->
    if not (List.mem_assoc "content-length" req.headers) then json_error flow 411 "Content-Length required"
    else if req.body_length = 0 then json_error flow 400 "empty file"
    else if req.body_length > max_upload then
      json_error flow 413 (Printf.sprintf "file too large (%s at most)" (fmt_size max_upload))
    else
      let name = q "file" in
      match upload ~name req.read_body with
      | Ok () ->
        Printf.printf "  uploaded %s to %s (%s)\n%!" name (q "source") (fmt_size req.body_length);
        Http_server.write_json flow 201 {|{"ok":true}|}
      | Error Source.Exists     -> json_error flow 409 (name ^ " already exists")
      | Error (Source.Invalid e) -> json_error flow 400 e
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception exn ->
        Printf.eprintf "upload %s to %s: %s\n%!" name (q "source") (Printexc.to_string exn);
        json_error flow 500 ("upload failed: " ^ Printexc.to_string exn)

(* GET /api/sources: what /api/stats says of each source, plus what the
   Sources tab can do with it. *)
let handle_sources (c : ctx) flow =
  let added = List.map fst (Store.added_sources c.store) in
  let watched = List.map (fun st -> st.src_name) !(c.ctl.source_status) in
  let can_upload name =
    List.mem name watched
    && List.exists (fun (src : Source.t) -> src.name = name && src.upload <> None) c.sources in
  let sources = List.map (function
    | `Assoc fields as j ->
      let name = Yojson.Basic.Util.(member "name" j |> to_string) in
      `Assoc (fields @ [("removable", `Bool (List.mem name added));
                        ("uploadable", `Bool (can_upload name))])
    | j -> j) (sources_json ~source_status:!(c.ctl.source_status) c.status_cache.stats_data) in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
    ("serve_mode", `Bool c.serve_mode);
    ("max_upload", `Int max_upload);
    ("sources",    `List sources)]))

(* GET /api/sources/files?source=NAME *)
let handle_source_files (c : ctx) flow (req : Http_server.request) =
  let source = Option.value ~default:"" (List.assoc_opt "source" req.query) in
  let files = Store.source_files c.store ~source in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`List (List.map (fun (f : Store.source_file) ->
    `Assoc [("name",   `String f.sf_name);
            ("doc_id", `Int f.sf_doc_id);
            ("status", `String (Doc_status.to_string f.sf_status));
            ("posts",  `Int f.sf_posts)]) files)))

(* POST /api/sources/feed, the feed's URL as the body.  It is fetched once
   first, so a link that isn't a feed is refused now rather than failing
   every 15 minutes; then it is stored (and watched again after a restart)
   and handed to the pipeline. *)
let handle_add_feed (c : ctx) ~env flow (req : Http_server.request) =
  let url = String.trim req.body in
  (* a fragment is never sent to the server; after '#' come dwitter's own
     parameters in a spec *)
  let url = match String.index_opt url '#' with Some i -> String.sub url 0 i | None -> url in
  if c.serve_mode then json_error flow 409 "pipeline not running (serve mode)"
  else if url = "" || String.exists (fun ch -> ch = ' ' || Char.code ch < 32) url then
    json_error flow 400 "paste the feed's link"
  else
    let spec = "rss:" ^ url in
    match Source.of_spec ~env ~data_dir:c.data_dir spec with
    | Error e -> json_error flow 400 e
    | Ok src when List.exists (fun st -> st.src_name = src.name) !(c.ctl.source_status) ->
      json_error flow 409 "this feed is already watched"
    | Ok src ->
      match src.list_docs () with
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception exn ->
        json_error flow 400 ("couldn't read the feed: "
                             ^ (match exn with Failure m -> m | e -> Printexc.to_string e))
      | [] -> json_error flow 400 "no items found: is this an RSS or Atom feed?"
      | items ->
        if not (Store.add_source c.store ~name:src.name ~spec) then
          json_error flow 409 "this feed is already added"
        else begin
          Eio.Stream.add c.ctl.commands (Types.Add_source spec);
          Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
            ("name", `String src.name); ("items", `Int (List.length items))]))
        end

(* POST /api/sources/remove?source=NAME: only sources added here; the
   configured ones belong to the command line. *)
let handle_remove_source (c : ctx) flow (req : Http_server.request) =
  let name = Option.value ~default:"" (List.assoc_opt "source" req.query) in
  if c.serve_mode then json_error flow 409 "pipeline not running (serve mode)"
  else if not (Store.remove_source c.store ~name) then
    json_error flow 400 "only sources added here can be removed here"
  else begin
    Eio.Stream.add c.ctl.commands (Types.Remove_source name);
    Http_server.write_json flow 200 {|{"ok":true}|}
  end

let handle_filter_search ~store ~filter_cache flow (req : Http_server.request) =
  let q = List.assoc_opt "q" req.query |> Option.value ~default:"" in
  let (docs, tags) = Store.search_filters store ~cache:filter_cache ~query:q in
  let json = `Assoc [
    ("docs", `List (List.map (fun s -> `String s) docs));
    ("tags", `List (List.map (fun s -> `String s) tags));
  ] |> Yojson.Basic.to_string in
  Http_server.write_json flow 200 json

let handle_random ~store flow =
  match Store.random_feed_item store with
  | None    -> Http_server.write_json flow 200 "null"
  | Some fi -> Http_server.write_json flow 200 (feed_item_to_json fi)

let handle_item ~store flow (req : Http_server.request) =
  let id        = match List.assoc_opt "id"   req.query with
    | Some s -> (try int_of_string s with _ -> 0) | None -> 0 in
  let item_type = List.assoc_opt "type" req.query |> Option.value ~default:"dweet" in
  if id <= 0 then Http_server.write_json flow 404 {|{"error":"not found"}|}
  else match Store.get_item_by_id store id item_type with
    | None    -> Http_server.write_json flow 404 {|{"error":"not found"}|}
    | Some fi -> Http_server.write_json flow 200 (feed_item_to_json fi)

let handle_logs ~get_logs flow =
  let entries = get_logs () in
  let json = `List (List.map (fun e -> `Assoc [
      ("doc", `String e.log_doc); ("tag", `String e.log_tag); ("msg", `String e.log_msg)])
      entries) |> Yojson.Basic.to_string in
  Http_server.write_json flow 200 json

let handle_leaderboard ~status_cache flow =
  let rows = status_cache.leaderboard in
  let row_to_json (r : Store.leaderboard_row) =
    let name = r.lb_name |> Filename.basename |> Filename.remove_extension in
    `Assoc [
      ("name",  `String name);
      ("total", `Int    r.lb_total);
      ("kinds", `Assoc (List.map (fun (k, n) -> (k, `Int n)) r.lb_kinds));
    ]
  in
  let json = `List (List.map row_to_json rows) |> Yojson.Basic.to_string in
  Http_server.write_json flow 200 json

let handle_flag (c : ctx) ~store flow (req : Http_server.request) =
  let id = match List.assoc_opt "id" req.query with
    | Some s -> (try int_of_string s with _ -> 0)
    | None   -> 0
  in
  if id <= 0 then
    Http_server.write_json flow 400 {|{"error":"missing id"}|}
  else begin
    let comment = String.trim req.body in
    Store.flag_dweet store id comment;
    (* The flag is stored; outside serve mode, have the pipeline act on it
       now (otherwise it is picked up at the next pipeline start). *)
    if c.serve_mode then Http_server.write_json flow 200 {|{"ok":true}|}
    else send_command c flow Types.Recompile_flagged
  end

let handle_post_now ~post_now flow =
  if post_now () then
    Http_server.write_json flow 200 {|{"ok":true}|}
  else
    Http_server.write_json flow 200 {|{"ok":false,"reason":"empty"}|}

let handle_get_strategy ~strategy_ref flow =
  Http_server.write_json flow 200
    (Printf.sprintf {|{"strategy":"%s"}|}
       (Types.strategy_name !strategy_ref))

let handle_set_strategy ~strategy_ref flow (req : Http_server.request) =
  match List.assoc_opt "name" req.query with
  | None -> Http_server.write_json flow 400 {|{"error":"missing name"}|}
  | Some name ->
    match Types.strategy_of_string name with
    | None -> Http_server.write_json flow 400 {|{"error":"unknown strategy"}|}
    | Some s ->
      strategy_ref := s;
      Printf.printf "  *** strategy: %s ***\n%!" name;
      Http_server.write_json flow 200
        (Printf.sprintf {|{"strategy":"%s"}|} name)

let handle_pause ~paused flow =
  paused := true;
  Printf.printf "  *** paused ***\n%!";
  Http_server.write_json flow 200 {|{"paused":true}|}

let handle_resume ~paused flow =
  paused := false;
  Printf.printf "  *** resumed ***\n%!";
  Http_server.write_json flow 200 {|{"paused":false}|}

let handle_paused ~paused flow =
  Http_server.write_json flow 200
    (Printf.sprintf {|{"paused":%b}|} !paused)

let handle_reset_feed ~store flow =
  Store.reset_feed store;
  Printf.printf "  *** feed reset ***\n%!";
  Http_server.write_json flow 200 {|{"ok":true}|}

(* Map a request path to a file under the web dir, or None if it could
   escape it.  Percent-escapes are decoded first (so "%2e%2e" and an encoded
   "/" are caught); any segment starting with '.' (".", "..", dotfiles) is
   refused, as are backslashes and NULs.  "/" serves index.html. *)
let static_path path =
  let decoded =
    let n = String.length path and buf = Buffer.create (String.length path) in
    let rec go i =
      if i < n then
        if path.[i] = '%' && i + 2 < n then
          match int_of_string_opt ("0x" ^ String.sub path (i + 1) 2) with
          | Some c -> Buffer.add_char buf (Char.chr c); go (i + 3)
          | None   -> Buffer.add_char buf '%'; go (i + 1)
        else (Buffer.add_char buf path.[i]; go (i + 1))
    in
    go 0; Buffer.contents buf
  in
  let segs = String.split_on_char '/' decoded |> List.filter (fun s -> s <> "") in
  let bad s = s.[0] = '.' || String.contains s '\\' || String.contains s '\000' in
  if segs = [] then Some "index.html"
  else if List.exists bad segs then None
  else Some (String.concat "/" segs)

let embedded = lazy (Hashtbl.of_seq (List.to_seq Web_assets.files))

(* From the web dir on disk when one is given (to work on the UI without
   rebuilding), else from the copy compiled into the binary. *)
let handle_static ~env ~web_dir flow path =
  let found content safe =
    Http_server.write_response flow 200 content ~headers:["Content-Type", Http_server.content_type safe] in
  let not_found () = Http_server.write_response flow 404 "Not Found" in
  match static_path path, web_dir with
  | None, _ -> not_found ()
  | Some safe, None ->
    (match Hashtbl.find_opt (Lazy.force embedded) safe with
     | Some content -> found content safe
     | None         -> not_found ())
  | Some safe, Some dir ->
    match Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / Filename.concat dir safe) with
    | content       -> found content safe
    | exception _   -> not_found ()

let route ~env (c : ctx) flow (req : Http_server.request) =
  let authed = Auth.authed c.auth req in
  let deny_api () =
    if Auth.has_password c.auth then Http_server.write_json flow 401 {|{"error":"unauthorized"}|}
    else Http_server.write_json flow 403 {|{"error":"no admin password yet: open /admin to set one"}|} in
  let deny_page () = Http_server.write_redirect flow (if Auth.has_password c.auth then "/login" else "/setup") in
  let guard_api  f = if authed then f () else deny_api  () in
  let guard_page f = if authed then f () else deny_page () in
  match req.meth, req.path with
  (* Public *)
  | "GET",  "/api/feed"          -> handle_feed          ~store:c.store flow req
  | "GET",  "/api/stream"        -> handle_sse           ~store:c.store c.broker flow req
  | "GET",  "/api/random"        -> handle_random        ~store:c.store flow
  | "GET",  "/api/item"          -> handle_item          ~store:c.store flow req
  | "GET",  "/api/filter-search" -> handle_filter_search ~store:c.store ~filter_cache:c.filter_cache flow req
  (* Auth *)
  | "GET",  "/login" when not (Auth.has_password c.auth) -> Http_server.write_redirect flow "/setup"
  | "GET",  "/login"            -> handle_static       ~env ~web_dir:c.web_dir flow "/login.html"
  | "GET",  "/setup" when Auth.has_password c.auth -> Http_server.write_redirect flow "/login"
  | "GET",  "/setup"            -> handle_static       ~env ~web_dir:c.web_dir flow "/setup.html"
  | "POST", "/api/login"        -> handle_login        ~env c.auth flow req
  | "POST", "/api/setup"        -> handle_setup        ~env c.auth flow req
  | "POST", "/api/logout"       -> handle_logout       c.auth flow req
  (* Admin page *)
  | "GET",  "/admin"            -> guard_page (fun () -> handle_static ~env ~web_dir:c.web_dir flow "/admin.html")
  | "GET",  "/admin.html"       -> guard_page (fun () -> handle_static ~env ~web_dir:c.web_dir flow "/admin.html")
  (* Admin APIs *)
  | "GET",  "/api/stats"        -> guard_api (fun () -> handle_stats        ~status_cache:c.status_cache ~llm_status:c.ctl.llm_status ~source_status:c.ctl.source_status flow)
  | "GET",  "/api/dweets"       -> guard_api (fun () -> handle_dweets       ~store:c.store flow req)
  | "GET",  "/api/syntheses"    -> guard_api (fun () -> handle_syntheses    ~store:c.store flow req)
  | "GET",  "/api/jobs"         -> guard_api (fun () -> handle_jobs         ~status_cache:c.status_cache ~llm_active_docs:c.ctl.llm_active_docs ~serve_mode:c.serve_mode flow)
  | "GET",  "/api/logs"         -> guard_api (fun () -> handle_logs         ~get_logs:c.get_logs flow)
  | "GET",  "/api/leaderboard"  -> guard_api (fun () -> handle_leaderboard  ~status_cache:c.status_cache flow)
  | "GET",  "/api/paused"       -> guard_api (fun () -> handle_paused       ~paused:c.ctl.paused flow)
  | "POST", "/api/post"         -> guard_api (fun () -> handle_post_now     ~post_now:c.post_now flow)
  | "POST", "/api/pause"        -> guard_api (fun () -> handle_pause        ~paused:c.ctl.paused flow)
  | "POST", "/api/resume"       -> guard_api (fun () -> handle_resume       ~paused:c.ctl.paused flow)
  | "POST", "/api/bump"         -> guard_api (fun () -> handle_boost c flow req Boost.Up)
  | "POST", "/api/drop"         -> guard_api (fun () -> handle_boost c flow req Boost.Down)
  | "POST", "/api/reset-boost"  -> guard_api (fun () -> handle_boost c flow req Boost.Normal)
  | "POST", "/api/retry"        -> guard_api (fun () -> handle_retry c flow req)
  | "POST", "/api/flag"         -> guard_api (fun () -> handle_flag c       ~store:c.store flow req)
  | "POST", "/api/reset-feed"   -> guard_api (fun () -> handle_reset_feed   ~store:c.store flow)
  | "GET",  "/api/sources"       -> guard_api (fun () -> handle_sources c flow)
  | "GET",  "/api/sources/files" -> guard_api (fun () -> handle_source_files c flow req)
  | "POST", "/api/sources/feed"  -> guard_api (fun () -> handle_add_feed c ~env flow req)
  | "POST", "/api/sources/remove" -> guard_api (fun () -> handle_remove_source c flow req)
  | "PUT",  "/api/sources/upload" -> guard_api (fun () -> handle_upload c flow req)
  | "GET",  "/api/strategy"     -> guard_api (fun () -> handle_get_strategy ~strategy_ref:c.ctl.strategy flow)
  | "POST", "/api/strategy"     -> guard_api (fun () -> handle_set_strategy ~strategy_ref:c.ctl.strategy flow req)
  (* Anything else under /api is a JSON error, never a static file *)
  | ("GET" | "POST" | "PUT"), path when String.starts_with ~prefix:"/api/" path ->
    Http_server.write_json flow 404 {|{"error":"not found"}|}
  | _, path when String.starts_with ~prefix:"/api/" path ->
    Http_server.write_json flow 405 {|{"error":"method not allowed"}|}
  | "GET",  path                -> handle_static       ~env ~web_dir:c.web_dir flow path
  | _,      _                   -> Http_server.write_response flow 405 "Method Not Allowed"

(* A failing handler answers 500 with a JSON error instead of dropping the
   connection, so API clients can tell a server error from a network one.
   (If the handler had already started writing, e.g. an SSE stream whose
   client went away, the extra write just fails and is ignored.) *)
let make_handler ~env (c : ctx) flow (req : Http_server.request) =
  try route ~env c flow req with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | Eio.Io (Eio.Net.E _, _) -> ()   (* the client went away (e.g. closed a stream) *)
  | exn ->
    Printf.eprintf "handler error %s %s: %s\n%!" req.meth req.path (Printexc.to_string exn);
    (try Http_server.write_json flow 500 {|{"error":"internal error"}|} with _ -> ())

let start ~env ~sw ~cfg (c : ctx) =
  let refresh_store = Store.open_db cfg.Types.db_path in
  Eio.Fiber.fork ~sw (fun () ->
    run_status_refresh ~env ~store:refresh_store ~status_cache:c.status_cache ~broker:c.broker);
  if not (Auth.has_password c.auth) then
    Printf.printf "No admin password yet: open http://localhost:%d/admin and enter setup code %s\n%!"
      cfg.port c.auth.setup_code;
  Printf.printf "Listening on http://localhost:%d\n%!" cfg.port;
  Http_server.run ~env ~sw ~port:cfg.port (make_handler ~env c)
    ~streamed:(fun meth path -> meth = "PUT" && path = "/api/sources/upload")
