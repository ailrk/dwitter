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
  queue     : event Eio.Stream.t;
  close     : unit -> unit;
  workspace : workspace_id;            (* it hears its workspace's items only *)
}

type broker = {
  mutable subs : subscriber list;
  mutex        : Eio.Mutex.t;
}

let subscriber_capacity = 64

(* The workspace a request is about: ?workspace=<id>, else Default (so
   clients that don't know workspaces see what they always saw; for a bot,
   the router names its token's workspace). *)
let workspace_of (req : Http_server.request) =
  match Option.bind (List.assoc_opt "workspace" req.query) int_of_string_opt with
  | Some n -> WorkspaceId n
  | None -> default_workspace

let make_broker () = { subs = []; mutex = Eio.Mutex.create () }

let subscribe broker sub =
  with_mutex broker.mutex (fun () -> broker.subs <- sub :: broker.subs)

let unsubscribe broker sub =
  with_mutex broker.mutex (fun () ->
    broker.subs <- List.filter (fun s -> s != sub) broker.subs)

(* [workspace]: a feed item's, heard by that workspace's subscribers only;
   None (status pings): heard by all. *)
let broadcast ?cursor ?workspace broker data =
  let msg = { cursor; data } in
  let stalled = with_mutex broker.mutex (fun () ->
    let ok, stalled = List.partition (fun s ->
      Eio.Stream.length s.queue < subscriber_capacity) broker.subs in
    (* below capacity, so [add] returns immediately *)
    List.iter (fun s ->
      if workspace = None || workspace = Some s.workspace then Eio.Stream.add s.queue msg) ok;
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

type ctx = {
  store        : Store.t;
  broker       : broker;
  filter_cache : (float * workspace_id * Store.filter_hits) option ref;
  status_cache : status_cache;
  ctl          : Types.pipeline_control;
  get_logs     : unit -> log_entry list;
  post_now     : unit -> bool;
  serve_mode   : bool;
  web_dir      : string option;   (* None: the copy built into the binary *)
  auth         : Auth.t;
}

(* --- Audit log --- *)

(* The workspace a request turned out to be about, for its audit entry:
   noted where it is checked ([about]), in a fiber-local slot, like
   Http_server.answered — so no list of paths has to know it. *)
let subject_key : workspace_id option ref Eio.Fiber.key = Eio.Fiber.create_key ()
let about w = Option.iter (fun r -> r := Some w) (Eio.Fiber.get subject_key)

(* An entry: by [who] (or, not signed in, the name someone gave), about
   [workspace] (None: the instance). *)
let record (c : ctx) ?(who : who option) ?(actor = "") ?workspace ~action ?(target = "") ?(detail = "")
    outcome =
  Store.add_audit c.store {
    au_id = 0; au_at = Unix.gettimeofday ();
    au_actor = (match who with Some w -> w.name | None -> actor);
    au_actor_id = Option.bind who (fun w -> w.account);
    au_workspace = Option.map (fun w ->
      (w, match Store.get_workspace c.store w with Some ws -> ws.ws_name | None -> "")) workspace;
    au_action = action; au_target = target; au_outcome = outcome; au_detail = detail }

let form_fields (req : Http_server.request) =
  String.split_on_char '&' (req.body ())
  |> List.filter_map (fun s ->
     match String.index_opt s '=' with
     | None -> None
     | Some i ->
       Some (Http_server.url_decode (String.sub s 0 i),
             Http_server.url_decode (String.sub s (i+1) (String.length s - i - 1))))

let field fields k = Option.value ~default:"" (List.assoc_opt k fields)

(* Signed in: a session cookie, then on to the admin panel (admins) or
   the feed (readers). *)
let with_session (c : ctx) flow req (w : who) =
  Http_server.write_response flow 302 ""
    ~headers:[ "Location",   (if Policy.may_use_panel c.store w then "/admin" else "/")
             ; "Set-Cookie", Printf.sprintf "authId=%s; %s" (Auth.start_session c.auth w) (cookie_attrs req) ]

(* Back to a form page, with the reason it failed for it to show. *)
let redirect_error flow page msg =
  Http_server.write_redirect flow (page ^ (if String.contains page '?' then "&" else "?")
                                   ^ "error=" ^ Util.url_encode msg)

(* Signing in, setting up and accepting an invite answer with a redirect
   either way, so they record their own outcome; a failure names whoever
   was tried. *)
let handle_login ~env (c : ctx) flow (req : Http_server.request) =
  let f = form_fields req in
  let name = String.trim (field f "name") in
  match Auth.login ~clock:(Eio.Stdenv.clock env) c.auth ~name ~password:(field f "password") with
  | Ok w             -> record c ~who:w ~action:"sign in" "ok"; with_session c flow req w
  | Error `No_users  -> Http_server.write_redirect flow "/setup"
  | Error `Wrong     ->
    record c ~actor:name ~action:"sign in" ~detail:"wrong name or password" "refused";
    redirect_error flow "/login" "Wrong name or password."

let handle_setup ~env (c : ctx) flow (req : Http_server.request) =
  let f = form_fields req in
  let name = String.trim (field f "name") in
  match Auth.setup ~clock:(Eio.Stdenv.clock env) c.auth ~code:(String.trim (field f "code"))
          ~name ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok w    -> record c ~who:w ~action:"set up the instance" "ok"; with_session c flow req w
  | Error e ->
    record c ~actor:name ~action:"set up the instance" ~detail:e "refused";
    redirect_error flow "/setup" e

(* POST /api/invite: an invite link's form creates the account. *)
let handle_accept_invite (c : ctx) flow (req : Http_server.request) =
  let f = form_fields req in
  let token = field f "token" and name = String.trim (field f "name") in
  match Auth.accept_invite c.auth ~token ~name ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok w    -> record c ~who:w ~action:"accept an invite" "ok"; with_session c flow req w
  | Error e ->
    record c ~actor:name ~action:"accept an invite" ~detail:e "refused";
    redirect_error flow ("/invite?token=" ^ Util.url_encode token) e

let handle_logout (auth : Auth.t) flow (req : Http_server.request) =
  Option.iter (Auth.end_session auth) (get_cookie req "authId");
  Http_server.write_response flow 302 ""
    ~headers:[ "Location",   "/"
             ; "Set-Cookie", "authId=; HttpOnly; Path=/; Max-Age=0" ]

(* --- Feed items: one JSON shape for /api/feed, /api/item, /api/random and
   the /api/stream events.  [cursor] marks the item's place in publishing
   order: pass it back as ?before= / ?after= on /api/feed, and it is the SSE
   event id on /api/stream (so Last-Event-ID resumes there). *)
let feed_item_to_json (fi : Store.feed_item) =
  (* sources as the public sees them: labels, never server paths *)
  let labels = List.sort_uniq compare (List.map Source.label fi.fi_sources) in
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
              ("doc_id",     match fi.fi_doc_ids with d :: _ -> `Int d | [] -> `Null);
              ("source",     match labels with l :: _ -> `String l | [] -> `Null)]
    else
      base @ [("source_docs", `List (List.map (fun d -> `String d) fi.fi_source_docs));
              ("doc_ids",     `List (List.map (fun d -> `Int d) fi.fi_doc_ids));
              ("sources",     `List (List.map (fun l -> `String l) labels))]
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
  | Some fi -> broadcast ~cursor:(Store.Cursor.of_item fi) ~workspace:fi.fi_workspace broker
                 (feed_item_to_json fi)
  | None    -> ()

(* SSE: occupies this fiber (already forked by http_server), blocks until
   the client disconnects.  Feed items are sent with their cursor as the
   event id.  A client reconnecting with Last-Event-ID first gets everything
   published after that item (replayed from the DB), then live events; it is
   subscribed before the replay so nothing published meanwhile is lost, and
   live events the replay already covered are skipped. *)
let replay_batch = 100

let handle_sse ~store broker flow (req : Http_server.request) =
  let workspace = workspace_of req in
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
    workspace;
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
          let items = Store.get_feed store ~cursor:(`After after) ~workspace ~limit:replay_batch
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
   sources the docs came from.  [workspace]: that workspace's only; without,
   every workspace's (the instance's stats). *)
let sources_json ?workspace ~(source_status : source_status list) (s : Store.stats) =
  let docs w name = Option.value ~default:0 (List.assoc_opt (w, name) s.docs_by_source) in
  let mine w = workspace = None || workspace = Some w in
  let ws_field (WorkspaceId n) = ("workspace", `Int n) in
  match source_status with
  | [] ->
    List.filter_map (fun ((w, name), n) ->
      if name = "" || not (mine w) then None
      else Some (`Assoc [("name", `String name); ws_field w; ("docs", `Int n); ("watched", `Bool false)]))
      s.docs_by_source
  | l ->
    List.map (fun st -> `Assoc [
      ("name",     `String st.src_name);
      ws_field st.src_workspace;
      ("docs",     `Int (docs st.src_workspace st.src_name));
      ("watched",  `Bool true);
      ("interval", `Float st.src_interval);
      ("keeps",    `Bool st.src_keeps);
      ("entries",  `Int st.src_entries);
      ("last_ok",  `Float st.src_last_ok);
      ("error",    `String st.src_error);
      ("uploadable", `Bool (st.src_upload <> None));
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

let handle_jobs ~status_cache ~llm_active_docs ~serve_mode flow req =
  let workspace = workspace_of req in
  let rows = List.filter (fun (r : Store.doc_status_row) -> r.workspace = workspace) status_cache.jobs in
  let active = !llm_active_docs in
  let jobs =
    `List (List.map (fun r ->
      let llm_active = List.mem r.Store.doc_id active in
      Yojson.Basic.from_string (doc_status_to_json ~llm_active r)) rows)
  in
  let json = `Assoc [("serve_mode", `Bool serve_mode); ("jobs", jobs)]
             |> Yojson.Basic.to_string in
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
    (* source=LABEL, repeatable (a label is a URL for a feed: it may hold
       commas); each label stands for the sources showing it *)
    let labels = List.filter_map (fun (k, v) -> if k = "source" && v <> "" then Some v else None)
                   req.query in
    let sources = List.filter (fun n -> List.mem (Source.label n) labels)
                    (Store.doc_source_names store) in
    let items =
      if labels <> [] && sources = [] then []   (* no such source: nothing, not everything *)
      else Store.get_feed store ?cursor ~workspace:(workspace_of req) ~limit:(min limit max_page)
             ~offset:(if cursor = None then offset else 0)
             ~item_type ~tags:(split_csv (q "tags")) ~docs:(split_csv (q "docs")) ~sources () in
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

(* An admin command that answers: sent to the pipeline, its reply awaited. *)
let ask (c : ctx) flow make k =
  if c.serve_mode then json_error flow 409 "pipeline not running (serve mode)"
  else begin
    let reply, resolver = Eio.Promise.create () in
    Eio.Stream.add c.ctl.commands (make resolver);
    k (Eio.Promise.await reply)
  end

let workspace_sources (c : ctx) workspace =
  List.filter (fun st -> st.src_workspace = workspace) !(c.ctl.source_status)

let find_source (c : ctx) workspace name =
  List.find_opt (fun st -> st.src_name = name) (workspace_sources c workspace)

(* PUT /api/sources/upload?source=NAME&file=FILE_NAME, the file as the body
   (streamed to its destination, never held in memory).  The watcher picks
   the file up on its source's next listing. *)
let handle_upload (c : ctx) flow (req : Http_server.request) =
  let q k = Option.value ~default:"" (List.assoc_opt k req.query) in
  match find_source c (workspace_of req) (q "source") with
  | None -> json_error flow 404 "no such source"
  | Some { src_upload = None; _ } -> json_error flow 400 "this source takes no uploads"
  | Some { src_upload = Some upload; _ } ->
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
      | Error Upload_exists      -> json_error flow 409 (name ^ " already exists")
      | Error (Upload_invalid e) -> json_error flow 400 e
      | Error (Upload_failed e)  -> json_error flow 502 e
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception exn ->
        Printf.eprintf "upload %s to %s: %s\n%!" name (q "source") (Printexc.to_string exn);
        json_error flow 500 ("upload failed: " ^ error_message exn)

(* GET /api/sources: each source as /api/stats has it, plus whether the
   admin UI may remove it (it was added there). *)
let handle_sources (c : ctx) flow req =
  let workspace = workspace_of req in
  let added = List.filter_map (fun (w, name, _) -> if w = workspace then Some name else None)
                (Store.added_sources c.store) in
  let sources = List.map (function
    | `Assoc fields ->
      let name = match List.assoc_opt "name" fields with Some (`String n) -> n | _ -> "" in
      `Assoc (("removable", `Bool (List.mem name added)) :: fields)
    | j -> j) (sources_json ~workspace ~source_status:(workspace_sources c workspace) c.status_cache.stats_data) in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
    ("serve_mode", `Bool c.serve_mode);
    ("max_upload", `Int max_upload);
    ("sources",    `List sources)]))

(* GET /api/sources/files?source=NAME *)
let handle_source_files (c : ctx) flow (req : Http_server.request) =
  let source = Option.value ~default:"" (List.assoc_opt "source" req.query) in
  let files = Store.source_files c.store ~workspace:(workspace_of req) ~source in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`List (List.map (fun (f : Store.source_file) ->
    `Assoc [("name",   `String f.sf_name);
            ("doc_id", `Int f.sf_doc_id);
            ("status", `String (Doc_status.to_string f.sf_status));
            ("posts",  `Int f.sf_posts)]) files)))

(* POST /api/sources/feed, the feed's URL as the body. *)
let handle_add_feed (c : ctx) flow (req : Http_server.request) =
  let url = String.trim (req.body ()) in
  (* a fragment never reaches the server; in a spec, dwitter's own
     parameters follow '#' *)
  let url = match String.index_opt url '#' with Some i -> String.sub url 0 i | None -> url in
  if url = "" || String.exists (fun ch -> ch = ' ' || Char.code ch < 32) url then
    json_error flow 400 "paste the feed's link"
  else
    ask c flow (fun reply -> Types.Add_source { workspace = workspace_of req; spec = "rss:" ^ url; reply }) (function
      | Ok name -> Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [("name", `String name)]))
      | Error e -> json_error flow 400 e)

(* POST /api/sources/remove?source=NAME *)
let handle_remove_source (c : ctx) flow (req : Http_server.request) =
  let name = Option.value ~default:"" (List.assoc_opt "source" req.query) in
  ask c flow (fun reply -> Types.Remove_source { workspace = workspace_of req; name; reply }) (function
    | Ok ()   -> Http_server.write_json flow 200 {|{"ok":true}|}
    | Error e -> json_error flow 400 e)

(* --- Accounts --- *)

(* A JSON object body's string and integer fields, as strings. *)
let json_fields (req : Http_server.request) =
  match Yojson.Basic.from_string (req.body ()) with
  | `Assoc kv -> List.filter_map (fun (k, v) -> match v with
      | `String s -> Some (k, s) | `Int n -> Some (k, string_of_int n)
      | `Bool b -> Some (k, string_of_bool b) | _ -> None) kv
  | _ -> []
  | exception Yojson.Json_error _ -> []

let reply flow = function
  | Ok ()   -> Http_server.write_json flow 200 {|{"ok":true}|}
  | Error e -> json_error flow 400 e

let role_param f = match Role.of_string (field f "role") with
  | Some r -> Ok r
  | None -> Error "role must be owner, account_manager or user"

let access_param f = match Access.of_string (field f "access") with
  | Some a -> Ok a
  | None -> Error "access must be manager, editor or reader"

let id_param f = match int_of_string_opt (field f "id") with
  | Some id -> Ok id
  | None -> Error "missing id"

let ( let* ) = Result.bind

(* GET /api/me: who, what across the instance, and in which workspaces *)
let handle_me (c : ctx) flow (w : who) =
  let names = Store.workspaces c.store in
  let workspaces = List.filter_map (fun (id, access) ->
    Option.map (fun name ->
      let (WorkspaceId n) = id in
      `Assoc [("id", `Int n); ("name", `String name); ("access", `String (Access.to_string access))])
      (List.assoc_opt id names)) (Policy.workspaces_of c.store (Some w)) in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
    ("name", `String w.name); ("role", `String (Role.to_string w.role));
    ("admin_panel", `Bool (Policy.may_use_panel c.store w));
    ("manages_accounts", `Bool (Role.manages_accounts w.role));
    ("workspaces", `List workspaces);
    (* its password is --owner-password's, not changed here *)
    ("fixed_password", `Bool (w.account = None))]))

(* POST /api/me/password {current, password, confirm} *)
let handle_change_password ~env (c : ctx) flow req (w : who) =
  let f = json_fields req in
  reply flow (Auth.change_password ~clock:(Eio.Stdenv.clock env) c.auth w
                ~session:(get_cookie req "authId")
                ~current:(field f "current") ~password:(field f "password") ~confirm:(field f "confirm"))

(* GET /api/users: accounts, each with whether [actor] may manage it, the
   pending invites it may revoke, and the roles it may give — so the page
   shows only what it can do (the rules are Policy's). *)
let handle_users (c : ctx) flow (actor : who) =
  let may role = `Bool (Role.may_manage actor.role role) in
  let users = List.map (fun (u : Store.user) -> `Assoc [
      ("id", `Int u.user_id); ("name", `String u.user_name);
      ("role", `String (Role.to_string u.user_role)); ("created_at", `Float u.user_created);
      ("manageable", may u.user_role)])
      (Store.list_users c.store) in
  (* the invites [actor] could have made, so may revoke: no one else's *)
  let invites = List.filter_map (fun (i : Store.invite) ->
      if not (Policy.allows c.store actor (Policy.Invite (i.invite_role, i.invite_membership))) then None
      else Some (`Assoc ([
        ("id", `Int i.invite_id); ("role", `String (Role.to_string i.invite_role));
        ("created_at", `Float i.invite_created); ("expires_at", `Float i.invite_expires)]
        @ match i.invite_membership with
          | Some (WorkspaceId w, a) -> [("workspace", `Int w); ("access", `String (Access.to_string a))]
          | None -> [])))
      (Store.list_invites c.store) in
  let grantable = List.filter (Role.may_manage actor.role) Role.[User; Account_manager; Owner] in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
    ("users", `List users); ("invites", `List invites);
    ("grantable", `List (List.map (fun r -> `String (Role.to_string r)) grantable));
    ("owner_password_account", `Bool (Auth.has_builtin_owner c.auth))]))

(* POST /api/users/{add,role,password,delete}, /api/invites{,/delete}: JSON
   bodies; [actor] is who asks (Policy decides what they may do). *)
let handle_user_action (c : ctx) flow req (actor : who) action =
  let f = json_fields req in
  let auth = c.auth in
  match action with
  | `Add ->
    reply flow (let* role = role_param f in
                Auth.add_user auth actor ~name:(String.trim (field f "name")) ~role ~password:(field f "password")
                |> Result.map ignore)
  | `Role     -> reply flow (let* id = id_param f in let* role = role_param f in Auth.set_role auth actor ~id ~role)
  | `Password -> reply flow (let* id = id_param f in Auth.reset_password auth actor ~id ~password:(field f "password"))
  | `Delete   -> reply flow (let* id = id_param f in Auth.delete_user auth actor ~id)
  | `Invite ->
    (* with "workspace" and "access": the account joins that workspace too *)
    let membership () = match int_of_string_opt (field f "workspace") with
      | None -> Ok None
      | Some w -> let* a = access_param f in Ok (Some (WorkspaceId w, a)) in
    (match (let* role = role_param f in let* membership = membership () in
            Option.iter (fun (w, _) -> about w) membership;
            Auth.create_invite auth actor ~role ?membership ()) with
     | Ok token ->
       Http_server.write_json flow 200 (Yojson.Basic.to_string
         (`Assoc [("link", `String ("/invite?token=" ^ token))]))
     | Error e -> json_error flow 400 e)
  | `Delete_invite -> reply flow (let* id = id_param f in Auth.delete_invite auth actor ~id)

(* --- Workspaces --- *)

let workspace_param f = match int_of_string_opt (field f "id") with
  | Some id -> Ok (WorkspaceId id)
  | None -> Error "missing id"

(* Run [k] if [actor] may do [action] (Policy); else 403, saying why. *)
let if_allowed (c : ctx) flow actor action k =
  match Policy.check c.store actor action with
  | Ok () -> k ()
  | Error e -> json_error flow 403 e

(* GET /api/workspaces: the workspaces [actor] may see, and deleted ones
   (restorable until purge_at) it runs; [manageable]: it runs it (members,
   visibility, deleting). *)
let handle_workspaces (c : ctx) flow (actor : who) =
  let runs w = Policy.allows c.store actor (Policy.Run_workspace w) in
  let item ((w : Store.workspace), docs) =
    let (WorkspaceId id) = w.ws_id in
    `Assoc ([("id", `Int id); ("name", `String w.ws_name); ("docs", `Int docs);
             ("legal_hold", `Bool w.ws_legal_hold);
             ("visibility", `String (Visibility.to_string w.ws_visibility));
             ("manageable", `Bool (runs w.ws_id));
             ("default", `Bool (w.ws_id = default_workspace))]
            @ match w.ws_deleted_at with
              | Some t -> [("deleted_at", `Float t); ("purge_at", `Float (t +. Workspace.undo_window))]
              | None -> []) in
  let seen ((w : Store.workspace), _) =
    if w.ws_deleted_at = None then Policy.access c.store (Some actor) w.ws_id <> None else runs w.ws_id in
  Http_server.write_json flow 200 (Yojson.Basic.to_string
    (`Assoc [("workspaces", `List (List.map item (List.filter seen (Store.all_workspaces c.store))))]))

(* POST /api/workspaces/{add,delete,restore,hold,visibility}: JSON bodies,
   "id" the workspace.  Adding, deleting and restoring start or stop
   sources: the pipeline does them. *)
let handle_workspace_action (c : ctx) flow req (actor : who) action =
  let f = json_fields req in
  let on_workspace need k = match workspace_param f with
    | Error e -> json_error flow 400 e
    | Ok w -> about w; if_allowed c flow actor (need w) (fun () -> k w) in
  let run w = Policy.Run_workspace w in
  let pipeline cmd workspace = ask c flow (fun reply -> cmd workspace reply) (reply flow) in
  match action with
  | `Add ->
    if_allowed c flow actor Policy.Create_workspace (fun () ->
      ask c flow (fun reply -> Types.Create_workspace { name = field f "name"; reply }) (function
        | Ok (WorkspaceId id as w) ->
          about w;
          (* the creator runs it; it was made just now, so this holds *)
          Option.iter (fun user -> ignore (Workspace.set_member c.store w ~user Access.Manager))
            (Policy.creator_member actor);
          Http_server.write_json flow 200 (Printf.sprintf {|{"id":%d}|} id)
        | Error e -> json_error flow 400 e))
  | `Delete  -> on_workspace run (pipeline (fun workspace reply -> Types.Delete_workspace { workspace; reply }))
  | `Restore -> on_workspace run (pipeline (fun workspace reply -> Types.Restore_workspace { workspace; reply }))
  | `Visibility ->
    on_workspace run (fun w -> reply flow (
      match Visibility.of_string (field f "visibility") with
      | Some v -> Workspace.set_visibility c.store w v
      | None -> Error "visibility must be private, internal or public"))
  | `Hold ->
    on_workspace (fun _ -> Policy.Hold_workspace) (fun w ->
      reply flow (Workspace.set_legal_hold c.store w (field f "on" = "true")))

(* GET /api/workspaces/members?id= *)
let handle_members (c : ctx) flow req (actor : who) =
  match Option.bind (List.assoc_opt "id" req.Http_server.query) int_of_string_opt with
  | None -> json_error flow 400 "missing id"
  | Some id ->
    let workspace = WorkspaceId id in
    if_allowed c flow actor (Policy.Run_workspace workspace) (fun () ->
      Http_server.write_json flow 200 (Yojson.Basic.to_string (`List (List.map (fun ((u : Store.user), a) ->
        `Assoc [("id", `Int u.user_id); ("name", `String u.user_name);
                ("access", `String (Access.to_string a))])
        (Store.members c.store ~workspace)))))

(* POST /api/workspaces/members/{set,remove} {id, user, access} *)
let handle_member_action (c : ctx) flow req (actor : who) action =
  let f = json_fields req in
  match workspace_param f, int_of_string_opt (field f "user") with
  | Error e, _ -> json_error flow 400 e
  | _, None -> json_error flow 400 "missing user"
  | Ok workspace, Some user ->
    about workspace;
    if_allowed c flow actor (Policy.Run_workspace workspace) (fun () -> reply flow (
      match action with
      | `Set    -> let* a = access_param f in Workspace.set_member c.store workspace ~user a
      | `Remove -> Workspace.remove_member c.store workspace ~user))

let handle_filter_search ~store ~filter_cache flow (req : Http_server.request) =
  let q = List.assoc_opt "q" req.query |> Option.value ~default:"" in
  let hits = Store.search_filters store ~cache:filter_cache ~workspace:(workspace_of req)
               ~source_label:Source.label ~query:q in
  let strings l = `List (List.map (fun s -> `String s) l) in
  let json = `Assoc [
    ("docs",    strings hits.hit_docs);
    ("tags",    strings hits.hit_tags);
    ("sources", strings hits.hit_sources);
  ] |> Yojson.Basic.to_string in
  Http_server.write_json flow 200 json

let handle_random ~store flow req =
  match Store.random_feed_item ~workspace:(workspace_of req) store with
  | None    -> Http_server.write_json flow 200 "null"
  | Some fi -> Http_server.write_json flow 200 (feed_item_to_json fi)

(* ?id=&type= (dweet by default): the feed item, if there is one *)
let item_param store (req : Http_server.request) =
  match Option.bind (List.assoc_opt "id" req.query) int_of_string_opt with
  | Some id when id > 0 ->
    Store.get_item_by_id store id (Option.value ~default:"dweet" (List.assoc_opt "type" req.query))
  | _ -> None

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
    let comment = String.trim (req.body ()) in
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

(* GET /api/audit?workspace=<id>|all[&before=<entry id>][&limit=][&format=csv]:
   a workspace's entries, for the owner and its managers, or everyone's, for
   the owner; newest first.  As CSV it is an export, and recorded as one. *)
let handle_audit (c : ctx) flow (req : Http_server.request) (actor : who) =
  let q k = List.assoc_opt k req.query in
  let int_q k = Option.bind (q k) int_of_string_opt in
  let csv = q "format" = Some "csv" in
  let scope = match q "workspace" with
    | Some "all" -> Ok (`All, Policy.Run_instance)
    | Some w -> (match int_of_string_opt w with
        | Some n -> Ok (`Workspace (WorkspaceId n), Policy.Run_workspace (WorkspaceId n))
        | None -> Error "workspace must be an id or all")
    | None -> Error "missing workspace" in
  match scope with
  | Error e -> json_error flow 400 e
  | Ok (scope, need) ->
    if_allowed c flow actor need @@ fun () ->
    let limit = if csv then max_int else min 200 (Option.value ~default:50 (int_q "limit")) in
    let entries = Store.audit_entries c.store ~scope ?before:(int_q "before") ~limit () in
    let where (e : Store.audit_entry) = Option.map (fun (WorkspaceId n, name) -> (n, name)) e.au_workspace in
    if csv then begin
      (* quoted; a cell a spreadsheet would run as a formula starts with ' *)
      let cell v =
        let v = if v <> "" && String.contains "=+-@" v.[0] then "'" ^ v else v in
        "\"" ^ String.concat "\"\"" (String.split_on_char '"' v) ^ "\"" in
      let row l = String.concat "," (List.map cell l) ^ "\r\n" in
      let body = row ["id"; "at"; "actor"; "workspace"; "action"; "target"; "outcome"; "detail"]
        ^ String.concat "" (List.map (fun (e : Store.audit_entry) ->
            row [string_of_int e.au_id; Util.iso8601 e.au_at; e.au_actor;
                 (match where e with Some (n, name) -> Printf.sprintf "%d %s" n name | None -> "");
                 e.au_action; e.au_target; e.au_outcome; e.au_detail]) entries) in
      record c ~who:actor ?workspace:(match scope with `Workspace w -> Some w | `All -> None)
        ~action:"export the audit log" ~target:(Printf.sprintf "%d entries" (List.length entries)) "ok";
      Http_server.write_response flow 200 body
        ~headers:["Content-Type", "text/csv; charset=utf-8";
                  "Content-Disposition", "attachment; filename=\"dwitter-audit.csv\""]
    end else
      Http_server.write_json flow 200 (Yojson.Basic.to_string (`List (List.map (fun (e : Store.audit_entry) ->
        `Assoc ([("id", `Int e.au_id); ("at", `Float e.au_at); ("actor", `String e.au_actor);
                 ("action", `String e.au_action); ("target", `String e.au_target);
                 ("outcome", `String e.au_outcome); ("detail", `String e.au_detail)]
                @ match where e with
                  | Some (n, name) -> [("workspace", `Int n); ("workspace_name", `String name)]
                  | None -> [])) entries)))

(* A change's audit entry: by [who], about the workspace its handler
   noted ([subject]), with how it went ([answer]).  What it was about: the
   query and the body's fields that name things (never a password), or the
   text a flag or a feed sends. *)
let audit_request (c : ctx) ~who ~(req : Http_server.request) ~subject answer =
  let fields = if req.meth = "POST" then json_fields req else [] in
  let naming = ["name"; "role"; "id"; "user"; "access"; "workspace"; "on"; "visibility"] in
  let target = String.concat " " (List.map (fun (k, v) -> k ^ "=" ^ v)
      (List.filter (fun (k, _) -> k <> "workspace") req.query
       @ List.filter (fun (k, _) -> List.mem k naming) fields)
    @ (if List.mem req.path ["/api/flag"; "/api/sources/feed"] then [String.trim (req.body ())] else [])) in
  let error_of body = match Yojson.Basic.from_string body with
    | `Assoc kv -> (match List.assoc_opt "error" kv with Some (`String e) -> Some e | _ -> None)
    | _ -> None
    | exception Yojson.Json_error _ -> None in
  let outcome, detail = match answer with
    | Some (status, _) when status < 400 -> "ok", ""
    | Some (status, body) ->
      (if status = 401 || status = 403 then "refused" else "failed"),
      Option.value ~default:(Util.utf8_prefix body 300) (error_of body)
    | None -> "failed", "no answer (an internal error)" in
  record c ?who ?workspace:subject ~action:(req.meth ^ " " ^ req.path)
    ~target:(Util.utf8_prefix target 500) ~detail outcome

(* Who may do what:
   - a workspace's feed (its page and read APIs): who may read it — its
     members, and others as its visibility allows (Policy.access);
   - its uploads and flags: its editors; its sources and pipeline: its
     managers;
   - the instance (stats, logs, pausing, strategy): the owner;
   - one's own profile: anyone signed in;
   - the admin panel: whoever manages accounts or edits a workspace;
     which accounts and members they may change is Policy's.
   Refused: an API answers 401 (sign in) / 403 (not allowed, or no owner
   yet) / 404 (an item not to be seen); a page redirects to /setup or
   /login. *)
let route ~env (c : ctx) flow (req : Http_server.request) =
  let who = Auth.who c.auth ~session:(get_cookie req "authId") ~bearer:(bearer_token req) in
  (* a bot's token is for one workspace: what it asks about, unless named *)
  let req = match who with
    | Some { reach = Only (WorkspaceId n, _); _ } when not (List.mem_assoc "workspace" req.query) ->
      { req with query = ("workspace", string_of_int n) :: req.query }
    | _ -> req in
  let has_users = Auth.has_users c.auth in
  let deny_api ?(why = "not allowed") () = match who with
    | _ when not has_users -> json_error flow 403 "no owner yet: open /admin to set one up"
    | None   -> json_error flow 401 "sign in first"
    | Some _ -> json_error flow 403 why in
  let deny_page () = Http_server.write_redirect flow
      (if not has_users then "/setup" else if who = None then "/login" else "/") in
  (* Who may: the guards below run [f] (given the account, for the ones
     that need it) or refuse. *)
  let panel = match who with Some w when Policy.may_use_panel c.store w -> Some w | _ -> None in
  let panel_api      f = match panel with Some w -> f w | None -> deny_api () in
  let panel_page     f = if panel <> None then f () else deny_page () in
  let signed_in_api  f = match who with Some w -> f w | None -> deny_api () in
  let signed_in_page f = if who <> None then f () else deny_page () in
  let instance_api   f = match who with
    | Some w -> (match Policy.check c.store w Policy.Run_instance with
        | Ok () -> f ()
        | Error why -> deny_api ~why ())
    | None -> deny_api () in
  (* [need] access to a workspace: the one asked about, a doc's, an item's *)
  let allows need ws = match Policy.access c.store who ws with
    | Some a -> Access.at_least a need
    | None -> false in
  let in_ws need ws f =
    about ws;
    if allows need ws then f ()
    else deny_api ~why:(Printf.sprintf "this needs %s access to the workspace" (Access.to_string need)) () in
  let in_workspace need f = in_ws need (workspace_of req) f in
  let on_doc need f = match Option.bind (doc_id_param req) (Store.doc_workspace c.store) with
    | Some ws -> in_ws need ws f
    | None -> json_error flow 404 "no such doc" in
  (* an item one may not read is not found, as if there were none *)
  let on_item need f = match item_param c.store req with
    | Some fi when allows Access.Reader fi.fi_workspace -> in_ws need fi.fi_workspace (fun () -> f fi)
    | _ -> json_error flow 404 "not found" in
  let page file = handle_static ~env ~web_dir:c.web_dir flow file in
  (* The feed page, for a workspace one may read; without ?workspace=, the
     first one may read *)
  let feed_page () =
    if allows Access.Reader (workspace_of req) then page "/index.html"
    else match List.assoc_opt "workspace" req.query, Policy.workspaces_of c.store who, panel, who with
      | None, (WorkspaceId n, _) :: _, _, _ -> Http_server.write_redirect flow (Printf.sprintf "/?workspace=%d" n)
      | _, _, _, None -> deny_page ()
      | _, _, Some _, _ -> Http_server.write_redirect flow "/admin"
      | _, _, None, Some _ ->
        Http_server.write_response flow 403
          "You can't read this workspace. Ask its manager to add you, or sign in as someone else (/logout)." in
  let open Access in
  let dispatch () = match req.meth, req.path with
  (* A workspace's feed: for whoever may read it *)
  | "GET",  ("/" | "/index.html") -> feed_page ()
  | "GET",  "/api/feed"          -> in_workspace Reader (fun () -> handle_feed          ~store:c.store flow req)
  | "GET",  "/api/stream"        -> in_workspace Reader (fun () -> handle_sse           ~store:c.store c.broker flow req)
  | "GET",  "/api/random"        -> in_workspace Reader (fun () -> handle_random        ~store:c.store flow req)
  | "GET",  "/api/filter-search" -> in_workspace Reader (fun () -> handle_filter_search ~store:c.store ~filter_cache:c.filter_cache flow req)
  | "GET",  "/api/item"          -> on_item Reader (fun fi -> Http_server.write_json flow 200 (feed_item_to_json fi))
  (* Signing in *)
  | "GET",  "/login" when not has_users -> Http_server.write_redirect flow "/setup"
  | "GET",  "/login"            -> page "/login.html"
  | "GET",  "/setup" when has_users -> Http_server.write_redirect flow "/login"
  | "GET",  "/setup"            -> page "/setup.html"
  | "GET",  "/invite"           -> page "/invite.html"
  | "POST", "/api/login"        -> handle_login        ~env c flow req
  | "POST", "/api/setup"        -> handle_setup        ~env c flow req
  | "POST", "/api/invite"       -> handle_accept_invite c flow req
  | "POST", "/api/logout"       -> handle_logout       c.auth flow req
  (* One's own account *)
  | "GET",  "/profile"          -> signed_in_page (fun () -> page "/profile.html")
  | "GET",  "/api/me"           -> signed_in_api (handle_me c flow)
  | "POST", "/api/me/password"  -> signed_in_api (handle_change_password ~env c flow req)
  (* Accounts, workspaces and their members (Policy says who may change what) *)
  | "GET",  "/api/users"        -> panel_api (handle_users c flow)
  | "POST", "/api/users/add"    -> panel_api (fun w -> handle_user_action c flow req w `Add)
  | "POST", "/api/users/role"   -> panel_api (fun w -> handle_user_action c flow req w `Role)
  | "POST", "/api/users/password" -> panel_api (fun w -> handle_user_action c flow req w `Password)
  | "POST", "/api/users/delete" -> panel_api (fun w -> handle_user_action c flow req w `Delete)
  | "GET",  "/api/workspaces"   -> panel_api (handle_workspaces c flow)
  | "POST", "/api/workspaces/add"     -> panel_api (fun w -> handle_workspace_action c flow req w `Add)
  | "POST", "/api/workspaces/delete"  -> panel_api (fun w -> handle_workspace_action c flow req w `Delete)
  | "POST", "/api/workspaces/restore" -> panel_api (fun w -> handle_workspace_action c flow req w `Restore)
  | "POST", "/api/workspaces/hold"    -> panel_api (fun w -> handle_workspace_action c flow req w `Hold)
  | "POST", "/api/workspaces/visibility" -> panel_api (fun w -> handle_workspace_action c flow req w `Visibility)
  | "GET",  "/api/workspaces/members" -> panel_api (handle_members c flow req)
  | "POST", "/api/workspaces/members/set"    -> panel_api (fun w -> handle_member_action c flow req w `Set)
  | "POST", "/api/workspaces/members/remove" -> panel_api (fun w -> handle_member_action c flow req w `Remove)
  | "POST", "/api/invites"      -> panel_api (fun w -> handle_user_action c flow req w `Invite)
  | "POST", "/api/invites/delete" -> panel_api (fun w -> handle_user_action c flow req w `Delete_invite)
  | "GET",  "/api/audit"        -> panel_api (handle_audit c flow req)
  (* Admin page *)
  | "GET",  "/admin"            -> panel_page (fun () -> handle_static ~env ~web_dir:c.web_dir flow "/admin.html")
  | "GET",  "/admin.html"       -> panel_page (fun () -> handle_static ~env ~web_dir:c.web_dir flow "/admin.html")
  (* The instance: the owner's (reading whether it's paused, or its
     strategy, is for anyone in the admin panel) *)
  | "GET",  "/api/stats"        -> instance_api (fun () -> handle_stats        ~status_cache:c.status_cache ~llm_status:c.ctl.llm_status ~source_status:c.ctl.source_status flow)
  | "GET",  "/api/logs"         -> instance_api (fun () -> handle_logs         ~get_logs:c.get_logs flow)
  | "GET",  "/api/leaderboard"  -> instance_api (fun () -> handle_leaderboard  ~status_cache:c.status_cache flow)
  | "GET",  "/api/paused"       -> panel_api (fun _ -> handle_paused        ~paused:c.ctl.paused flow)
  | "POST", "/api/post"         -> instance_api (fun () -> handle_post_now     ~post_now:c.post_now flow)
  | "POST", "/api/pause"        -> instance_api (fun () -> handle_pause        ~paused:c.ctl.paused flow)
  | "POST", "/api/resume"       -> instance_api (fun () -> handle_resume       ~paused:c.ctl.paused flow)
  | "POST", "/api/reset-feed"   -> instance_api (fun () -> handle_reset_feed   ~store:c.store flow)
  | "GET",  "/api/strategy"     -> panel_api (fun _ -> handle_get_strategy  ~strategy_ref:c.ctl.strategy flow)
  | "POST", "/api/strategy"     -> instance_api (fun () -> handle_set_strategy ~strategy_ref:c.ctl.strategy flow req)
  | "POST", "/api/retry" when not (List.mem_assoc "id" req.query) -> instance_api (fun () -> handle_retry c flow req)
  (* A workspace's pipeline: its managers *)
  | "GET",  "/api/jobs"         -> in_workspace Manager (fun () -> handle_jobs ~status_cache:c.status_cache ~llm_active_docs:c.ctl.llm_active_docs ~serve_mode:c.serve_mode flow req)
  | "POST", "/api/bump"         -> on_doc Manager (fun () -> handle_boost c flow req Boost.Up)
  | "POST", "/api/drop"         -> on_doc Manager (fun () -> handle_boost c flow req Boost.Down)
  | "POST", "/api/reset-boost"  -> on_doc Manager (fun () -> handle_boost c flow req Boost.Normal)
  | "POST", "/api/retry"        -> on_doc Manager (fun () -> handle_retry c flow req)
  (* Its sources: listed and uploaded to by editors, changed by managers *)
  | "GET",  "/api/sources"       -> in_workspace Editor  (fun () -> handle_sources c flow req)
  | "GET",  "/api/sources/files" -> in_workspace Editor  (fun () -> handle_source_files c flow req)
  | "PUT",  "/api/sources/upload" -> in_workspace Editor (fun () -> handle_upload c flow req)
  | "POST", "/api/sources/feed"  -> in_workspace Manager (fun () -> handle_add_feed c flow req)
  | "POST", "/api/sources/remove" -> in_workspace Manager (fun () -> handle_remove_source c flow req)
  (* Its posts: flagged by editors *)
  | "POST", "/api/flag"         -> on_item Editor (fun _ -> handle_flag c ~store:c.store flow req)
  (* Anything else under /api is a JSON error, never a static file *)
  | ("GET" | "POST" | "PUT"), path when String.starts_with ~prefix:"/api/" path ->
    Http_server.write_json flow 404 {|{"error":"not found"}|}
  | _, path when String.starts_with ~prefix:"/api/" path ->
    Http_server.write_json flow 405 {|{"error":"method not allowed"}|}
  | "GET",  path                -> handle_static       ~env ~web_dir:c.web_dir flow path
  | _,      _                   -> Http_server.write_response flow 405 "Method Not Allowed"
  in
  (* Every change — any request but a GET — goes in the audit log with how
     it went; signing in, setting up and accepting an invite record their
     own (they answer with a redirect either way). *)
  let audited = req.meth <> "GET"
                && not (List.mem req.path ["/api/login"; "/api/setup"; "/api/invite"]) in
  if not audited then dispatch ()
  else begin
    let answer = ref None and subject = ref None in
    Fun.protect (fun () -> answer := Eio.Fiber.with_binding subject_key subject (fun () -> Http_server.answered dispatch))
      ~finally:(fun () ->
        try audit_request c ~who ~req ~subject:!subject !answer
        with e -> Printf.eprintf "audit: %s %s not recorded: %s\n%!" req.meth req.path (Printexc.to_string e))
  end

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
  if not (Auth.has_users c.auth) then
    Printf.printf "No owner yet: open http://localhost:%d/admin and enter setup code %s\n%!"
      cfg.port (Auth.setup_code c.auth);
  Printf.printf "Listening on http://localhost:%d\n%!" cfg.port;
  Http_server.run ~env ~sw ~port:cfg.port (make_handler ~env c)
