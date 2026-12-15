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

type broker = Sse.t

let make_broker = Sse.create
let broadcast = Sse.broadcast

(* Background loop: runs the heavy queries in a systhread (doesn't block
   the Eio event loop) and updates the cache.  One systhread at a time —
   the previous refresh must finish before the next sleep completes. *)
let run_status_refresh ~env ~store ~status_cache ~broker =
  let clock = Eio.Stdenv.clock env in
  let query () = (Store.get_pipeline_status store, Store.get_stats store, Store.get_leaderboard store) in
  (* recomputed only when something was written since: idle or paused, the
     queries (a third of a second on a large library) don't run at all *)
  let seen = ref (-1) in
  let refresh () =
    let version = Store.data_version store in
    if version <> !seen then begin
      let jobs, stats, leaderboard = Eio_unix.run_in_systhread query in
      seen := version;
      status_cache.jobs <- jobs;
      status_cache.stats_data <- stats;
      status_cache.leaderboard <- leaderboard;
      broadcast broker {|{"type":"status"}|}
    end
  in
  let rec loop () =
    (try refresh () with exn -> Printf.eprintf "status refresh: %s\n%!" (Printexc.to_string exn));
    Eio.Time.sleep clock 2.0;
    loop ()
  in
  loop ()

(* --- Auth middleware --- *)

(* "a=1; b=2" -> [("a", "1"); ("b", "2")] *)
let split_pairs ~sep text =
  let pair part =
    match String.index_opt part '=' with
    | Some i -> Some (String.trim (String.sub part 0 i), String.sub part (i + 1) (String.length part - i - 1))
    | None -> None
  in
  String.split_on_char sep text
  |> List.map String.trim
  |> List.filter_map pair

let get_cookie (req : Http_server.request) name =
  List.assoc_opt "cookie" req.headers
  |> Option.map (split_pairs ~sep:';')
  |> Fun.flip Option.bind (List.assoc_opt name)
  |> Option.map String.trim

let bearer_token (req : Http_server.request) =
  match List.assoc_opt "authorization" req.headers with
  | Some v when String.length v > 7 && String.lowercase_ascii (String.sub v 0 7) = "bearer " ->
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
  post_now     : workspace_id -> bool;   (* its next queued post, now *)
  serve_mode   : bool;
  web_dir      : string option;   (* None: the copy built into the binary *)
  data_dir     : string;          (* where uploads go *)
  auth         : Auth.t;
}

let record (c : ctx) = Audit.record c.store
let about = Audit.about

let form_fields (req : Http_server.request) =
  let decoded (k, v) = (Http_server.url_decode k, Http_server.url_decode v) in
  String.split_on_char '&' (req.body ())
  |> List.filter_map (fun part ->
         match String.index_opt part '=' with
         | Some i -> Some (decoded (String.sub part 0 i, String.sub part (i + 1) (String.length part - i - 1)))
         | None -> None)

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
  let clock = Eio.Stdenv.clock env in
  match Auth.login ~clock c.auth ~name ~password:(field f "password") with
  | Ok w ->
      record c ~who:w ~activity:Activity.sign_in Audit.Done;
      with_session c flow req w
  | Error `No_users ->
      Http_server.write_redirect flow "/setup"
  | Error `Wrong ->
      record c ~actor:name ~activity:Activity.sign_in ~detail:"wrong name or password" Audit.Refused;
      redirect_error flow "/login" "Wrong name or password."

let handle_setup ~env (c : ctx) flow (req : Http_server.request) =
  let f = form_fields req in
  let name = String.trim (field f "name") in
  let clock = Eio.Stdenv.clock env in
  let code = String.trim (field f "code") in
  match Auth.setup ~clock c.auth ~code ~name ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok w ->
      record c ~who:w ~activity:Activity.set_up Audit.Done;
      with_session c flow req w
  | Error e ->
      record c ~actor:name ~activity:Activity.set_up ~detail:e Audit.Refused;
      redirect_error flow "/setup" e

(* POST /api/invite: an invite link's form creates the account. *)
let handle_accept_invite (c : ctx) flow (req : Http_server.request) =
  let f = form_fields req in
  let token = field f "token" in
  let name = String.trim (field f "name") in
  match Auth.accept_invite c.auth ~token ~name ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok w ->
      record c ~who:w ~activity:Activity.accept_invite Audit.Done;
      with_session c flow req w
  | Error e ->
      record c ~actor:name ~activity:Activity.accept_invite ~detail:e Audit.Refused;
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
(* A dweet's point's fields to show with it: those its mode declares that
   aren't prose (dates, people, sums, choices...), by their labels. *)
let shown_fields store (fi : Store.feed_item) =
  let shown (spec : Field.spec) =
    match spec.kind, List.assoc_opt spec.name fi.fi_fields with
    | Field.Text, _ | _, None -> None
    | _, Some v -> Some (`Assoc [ ("name", `String spec.name); ("label", `String spec.label); ("value", `String (Field.show v)) ])
  in
  if fi.fi_fields = [] then []
  else
    match List.filter_map shown (Mode.fields_of_workspace store fi.fi_workspace) with
    | [] -> []
    | fields -> [ ("fields", `List fields) ]

(* Where a point comes from: its quote, and page when known. *)
let cite_json = function
  | None -> []
  | Some (c : Cite.t) ->
      [ ( "cite",
          `Assoc ([ ("quote", `String c.quote) ] @ Option.to_list (Option.map (fun p -> ("page", `Int p)) c.page)) ) ]

let feed_item_to_json store (fi : Store.feed_item) =
  let strings l = `List (List.map (fun x -> `String x) l) in
  (* sources as the public sees them: labels, never server paths *)
  let labels = List.sort_uniq compare (List.map Source.label fi.fi_sources) in
  let first = function
    | x :: _ -> x
    | [] -> `Null
  in
  let common =
    [ ("type", `String fi.fi_type)
    ; ("id", `Int fi.fi_id)
    ; ("cursor", `String Store.Cursor.(to_string (of_item fi)))
    ; ("content", `String fi.fi_content)
    ; ("tags", strings fi.fi_tags)
    ; ("created_at", `Float fi.fi_created_at)
    ]
  in
  let origin =
    if fi.fi_type = "dweet" then
      [ ("source_doc", `String fi.fi_source_doc)
      ; ("doc_id", first (List.map (fun d -> `Int d) fi.fi_doc_ids))
      ; ("source", first (List.map (fun l -> `String l) labels))
      ]
    else
      [ ("source_docs", strings fi.fi_source_docs)
      ; ("doc_ids", `List (List.map (fun d -> `Int d) fi.fi_doc_ids))
      ; ("sources", strings labels)
      ]
  in
  let optional =
    Option.to_list (Option.map (fun d -> ("diagram", `String d)) fi.fi_diagram)
    @ Option.to_list (Option.map (fun p -> ("doc_position", `Float p)) fi.fi_doc_position)
  in
  Yojson.Basic.to_string (`Assoc (common @ origin @ optional @ shown_fields store fi @ cite_json fi.fi_cite))

(* Announce a newly published item (a dweet just posted, a synthesis just
   saved).  Read back from the DB so the event carries the same fields — and
   the same cursor — as the feed. *)
let broadcast_item broker store ~item_type id =
  let announce (fi : Store.feed_item) =
    broadcast ~cursor:(Store.Cursor.of_item fi) ~workspace:fi.fi_workspace broker (feed_item_to_json store fi)
  in
  Option.iter announce (Store.get_item_by_id store id item_type)

(* SSE: occupies this fiber (already forked by http_server), blocks until
   the client disconnects.  Feed items are sent with their cursor as the
   event id.  A client reconnecting with Last-Event-ID first gets everything
   published after that item (replayed from the DB), then live events; it is
   subscribed before the replay so nothing published meanwhile is lost, and
   live events the replay already covered are skipped. *)
let replay_batch = 100

let handle_sse ~workspace ~store broker flow (req : Http_server.request) =
  let resume =
    List.assoc_opt "last-event-id" req.headers
    |> Fun.flip Option.bind (fun id -> Store.Cursor.of_string (String.trim id))
  in
  let head =
    "HTTP/1.1 200 OK\r\n\
     Content-Type: text/event-stream\r\n\
     Cache-Control: no-cache\r\n\
     Connection: keep-alive\r\n\r\n"
  in
  (* shutting the socket down makes a write stuck on a dead client fail *)
  let close () = try Eio.Flow.shutdown flow `All with _ -> () in
  let sub = Sse.subscriber ~close ~workspace in
  let stream bw =
    let send (event : Sse.event) =
      Option.iter (fun c -> Eio.Buf_write.printf bw "id: %s\n" (Store.Cursor.to_string c)) event.cursor;
      Eio.Buf_write.printf bw "data: %s\n\n" event.data;
      Eio.Buf_write.flush bw
    in
    let send_item fi = send { cursor = Some (Store.Cursor.of_item fi); data = feed_item_to_json store fi } in
    (* what was published after the client's last event: -> the last sent *)
    let rec replay after =
      let items =
        Store.get_feed store ~cursor:(`After after) ~workspace ~limit:replay_batch ~offset:0 ~item_type:None
          ~tags:[] ~docs:[] ()
      in
      List.iter send_item items;
      match List.rev items with
      | last :: _ when List.length items = replay_batch -> replay (Store.Cursor.of_item last)
      | last :: _ -> Store.Cursor.of_item last
      | [] -> after
    in
    (* live events, but those the replay already sent *)
    let rec live seen =
      let event = Sse.next sub in
      (match event.cursor, seen with
       | Some c, Some last when Store.Cursor.compare c last <= 0 -> ()
       | _ -> send event);
      live seen
    in
    Eio.Buf_write.string bw head;
    send { cursor = None; data = {|{"type":"status"}|} };
    live (Option.map replay resume)
  in
  (* subscribed before the replay, so nothing published meanwhile is lost *)
  Sse.subscribe broker sub;
  Fun.protect ~finally:(fun () -> Sse.unsubscribe broker sub) (fun () -> Eio.Buf_write.with_flow flow stream)

let doc_status_json ~llm_active (r : Store.doc_status_row) =
  let pending_kind (kind, n) = `Assoc [ ("k", `String kind); ("n", `Int n) ] in
  `Assoc
    [ ("doc_id", `Int r.doc_id)
    ; ("file_name", `String r.file_name)
    ; ("source", `String r.source)
    ; ("doc_status", `String (Doc_status.to_string r.doc_status))
    ; ("active_kind", `String r.active_kind)
    ; ("pending", `Int r.pending)
    ; ("running", `Int r.running)
    ; ("done", `Int r.done_count)
    ; ("failed", `Int r.failed)
    ; ("poi_count", `Int r.poi_count)
    ; ("dweet_count", `Int r.dweet_count)
    ; ("queue_priority", `Int r.queue_priority)
    ; ("boost", `String (Boost.to_string r.boost))
    ; ("llm_active", `Bool llm_active)
    ; ("pending_kinds", `List (List.map pending_kind r.pending_kinds))
    ; ("error", `String r.error)
    ; ("updated_at", `Float r.updated_at)
    ]

(* Configured sources with their docs; in serve mode (nothing watched) the
   sources the docs came from.  [workspace]: that workspace's only; without,
   every workspace's (the instance's stats). *)
let sources_json ?workspace ?removable ~(source_status : source_status list) (s : Store.stats) =
  let docs w name =
    List.assoc_opt (w, name) s.docs_by_source
    |> Option.value ~default:0
  in
  let mine w = workspace = None || workspace = Some w in
  let workspace_field (WorkspaceId n) = ("workspace", `Int n) in
  (* whether the admin UI may remove it, when asked *)
  let removable_field name =
    match removable with
    | Some removable -> [ ("removable", `Bool (removable name)) ]
    | None -> []
  in
  (* serve mode: the sources the docs came from *)
  let unwatched ((w, name), n) =
    if name = "" || not (mine w) then None
    else
      Some (`Assoc
        (removable_field name
         @ [ ("name", `String name)
           ; workspace_field w
           ; ("docs", `Int n)
           ; ("watched", `Bool false)
           ]))
  in
  let watched st =
    `Assoc
      (removable_field st.src_name
       @ [ ("name", `String st.src_name)
      ; workspace_field st.src_workspace
      ; ("docs", `Int (docs st.src_workspace st.src_name))
      ; ("watched", `Bool true)
      ; ("interval", `Float st.src_interval)
      ; ("keeps", `Bool st.src_keeps)
      ; ("entries", `Int st.src_entries)
      ; ("last_ok", `Float st.src_last_ok)
      ; ("error", `String st.src_error)
      ; ("uploadable", `Bool (st.src_upload <> None))
      ])
  in
  match source_status with
  | [] -> List.filter_map unwatched s.docs_by_source
  | configured -> List.map watched configured

let handle_stats ~status_cache ~llm_status ~source_status flow =
  let s = status_cache.stats_data in
  let backend (url, state) = `Assoc [ ("url", `String url); ("state", `String state) ] in
  `Assoc
    [ ("doc_total", `Int s.doc_total)
    ; ("doc_processing", `Int s.doc_processing)
    ; ("doc_done", `Int s.doc_done)
    ; ("doc_failed", `Int s.doc_failed)
    ; ("doc_removed", `Int s.doc_removed)
    ; ("task_pending", `Int s.task_pending)
    ; ("task_running", `Int s.task_running)
    ; ("task_done", `Int s.task_done)
    ; ("task_failed", `Int s.task_failed)
    ; ("poi_count", `Int s.poi_count)
    ; ("dweet_queued", `Int s.dweet_queued)
    ; ("dweet_posted", `Int s.dweet_posted)
    ; ("dweet_flagged", `Int s.dweet_flagged)
    ; ("synth_count", `Int s.synth_count)
    ; ("llm_backends", `List (List.map backend !llm_status))
    ; ("sources", `List (sources_json ~source_status:!source_status s))
    ]
  |> Yojson.Basic.to_string
  |> Http_server.write_json flow 200

let handle_jobs ~workspace ~status_cache ~llm_active_docs ~serve_mode flow =
  let active = !llm_active_docs in
  let job (r : Store.doc_status_row) = doc_status_json ~llm_active:(List.mem r.doc_id active) r in
  let jobs =
    status_cache.jobs
    |> List.filter (fun (r : Store.doc_status_row) -> r.workspace = workspace)
    |> List.map job
  in
  `Assoc [ ("serve_mode", `Bool serve_mode); ("jobs", `List jobs) ]
  |> Yojson.Basic.to_string
  |> Http_server.write_json flow 200

let bad_request flow message =
  Http_server.write_json flow 400 (Yojson.Basic.to_string (`Assoc [ ("error", `String message) ]))

let max_page = 100

(* A feed request's paging and filters, checked. *)
type feed_query = {
  limit     : int;
  offset    : int;
  cursor    : [ `Before of Store.Cursor.t | `After of Store.Cursor.t ] option;
  item_type : string option;
}

let feed_query (req : Http_server.request) =
  let ( let* ) = Result.bind in
  let query key = List.assoc_opt key req.query in
  let int_param key default =
    match Option.map int_of_string_opt (query key) with
    | None -> Ok default
    | Some (Some n) when n >= 0 -> Ok n
    | Some _ -> Error (Printf.sprintf "%s must be a non-negative integer" key)
  in
  let cursor_param key =
    match Option.map Store.Cursor.of_string (query key) with
    | None -> Ok None
    | Some (Some cursor) -> Ok (Some cursor)
    | Some None -> Error (Printf.sprintf "%s is not a valid cursor" key)
  in
  let* limit = int_param "limit" 20 in
  let* offset = int_param "offset" 0 in
  let* before = cursor_param "before" in
  let* after = cursor_param "after" in
  let* item_type =
    match query "type" with
    | Some t when t <> "dweet" && t <> "synthesis" -> Error "type must be dweet or synthesis"
    | t -> Ok t
  in
  let* cursor =
    match before, after with
    | Some _, Some _ -> Error "use either before or after, not both"
    | Some c, None -> Ok (Some (`Before c))
    | None, Some c -> Ok (Some (`After c))
    | None, None -> Ok None
  in
  Ok { limit; offset; cursor; item_type }

(* GET /api/feed — newest first, [limit] (≤ 100) per page.
   Paging: ?offset=N (web UI), or ?before=<cursor> for older items, or
   ?after=<cursor> for items published since, oldest first (bots catching
   up).  Filters: type=dweet|synthesis, tags=a,b, docs=name,... *)
let handle_feed ~workspace ~store flow (req : Http_server.request) =
  let list_param key =
    List.assoc_opt key req.query
    |> Option.fold ~none:[] ~some:(String.split_on_char ',')
    |> List.map String.trim
    |> List.filter (( <> ) "")
  in
  (* source=LABEL, repeatable (a label is a URL for a feed: it may hold
     commas); each label stands for the sources showing it *)
  let labels = List.filter_map (fun (k, v) -> if k = "source" && v <> "" then Some v else None) req.query in
  let sources = List.filter (fun name -> List.mem (Source.label name) labels) (Store.doc_source_names store) in
  let items q =
    if labels <> [] && sources = [] then []   (* no such source: nothing, not everything *)
    else
      Store.get_feed store ?cursor:q.cursor ~workspace ~limit:(min q.limit max_page)
        ~offset:(if q.cursor = None then q.offset else 0)
        ~item_type:q.item_type ~tags:(list_param "tags") ~docs:(list_param "docs") ~sources ()
  in
  match feed_query req with
  | Error e -> bad_request flow e
  | Ok q -> Http_server.write_json flow 200 ("[" ^ String.concat "," (List.map (feed_item_to_json store) (items q)) ^ "]")

let not_running flow = Http_server.write_json flow 409 {|{"error":"pipeline not running (serve mode)"}|}

let send_command (c : ctx) flow command =
  if c.serve_mode then not_running flow
  else begin
    Eio.Stream.add c.ctl.commands command;
    Http_server.write_json flow 200 {|{"ok":true}|}
  end

let doc_id_param (req : Http_server.request) =
  match Option.bind (List.assoc_opt "id" req.query) int_of_string_opt with
  | Some n when n > 0 -> Some n
  | _ -> None

(* bump / drop / reset-boost.  docs.boost is the one record of it: stored
   here, mirrored into the cached job rows so the UI sees it before the next
   refresh, and sent to the pipeline for its queue. *)
let handle_boost (c : ctx) flow req (boost : Boost.t) =
  let mirror doc_id (r : Store.doc_status_row) = if r.doc_id = doc_id then { r with boost } else r in
  match doc_id_param req with
  | None -> Http_server.write_json flow 400 {|{"error":"missing id"}|}
  | Some _ when c.serve_mode -> not_running flow
  | Some doc_id ->
      Store.set_doc_boost c.store doc_id boost;
      c.status_cache.jobs <- List.map (mirror doc_id) c.status_cache.jobs;
      send_command c flow (Types.Set_boost (doc_id, boost))

(* POST /api/retry?id=<doc_id> requeues that doc's dead-lettered tasks;
   without id, every failed task is requeued. *)
let handle_retry (c : ctx) flow (req : Http_server.request) =
  match List.assoc_opt "id" req.query, doc_id_param req with
  | None, _ -> send_command c flow (Types.Retry_failed None)
  | Some _, Some id -> send_command c flow (Types.Retry_failed (Some id))
  | Some _, None -> Http_server.write_json flow 400 {|{"error":"bad id"}|}

(* --- Sources --- *)

let max_upload = 1 lsl 30   (* 1 GiB *)

let json_error flow status message =
  Http_server.write_json flow status (Yojson.Basic.to_string (`Assoc [ ("error", `String message) ]))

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

let query_value (req : Http_server.request) key = Option.value ~default:"" (List.assoc_opt key req.query)

(* PUT /api/sources/upload?source=NAME&file=FILE_NAME, the file as the body
   (streamed to its destination, never held in memory).  The watcher picks
   the file up on its source's next listing. *)
let handle_upload ~workspace (c : ctx) flow (req : Http_server.request) =
  let source = query_value req "source" in
  let name = query_value req "file" in
  let store upload =
    match upload ~name req.read_body with
    | Ok () ->
        Printf.printf "  uploaded %s to %s (%s)\n%!" name source (fmt_size req.body_length);
        Http_server.write_json flow 201 {|{"ok":true}|}
    | Error Upload_exists -> json_error flow 409 (name ^ " already exists")
    | Error (Upload_invalid e) -> json_error flow 400 e
    | Error (Upload_failed e) -> json_error flow 502 e
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn ->
        Printf.eprintf "upload %s to %s: %s\n%!" name source (Printexc.to_string exn);
        json_error flow 500 ("upload failed: " ^ error_message exn)
  in
  let sized upload =
    if not (List.mem_assoc "content-length" req.headers) then json_error flow 411 "Content-Length required"
    else if req.body_length = 0 then json_error flow 400 "empty file"
    else if req.body_length > max_upload then
      json_error flow 413 (Printf.sprintf "file too large (%s at most)" (fmt_size max_upload))
    else store upload
  in
  match find_source c workspace source with
  | None -> json_error flow 404 "no such source"
  | Some { src_upload = None; _ } -> json_error flow 400 "this source takes no uploads"
  | Some { src_upload = Some upload; _ } -> sized upload

(* GET /api/workspace-stats: the numbers of /api/stats, for one workspace. *)
let handle_workspace_stats ~workspace (c : ctx) flow =
  let s = Store.get_workspace_stats c.store workspace in
  `Assoc
    [ ("doc_total", `Int s.doc_total); ("doc_processing", `Int s.doc_processing); ("doc_done", `Int s.doc_done)
    ; ("doc_failed", `Int s.doc_failed); ("doc_removed", `Int s.doc_removed)
    ; ("task_pending", `Int s.task_pending); ("task_running", `Int s.task_running)
    ; ("task_done", `Int s.task_done); ("task_failed", `Int s.task_failed)
    ; ("poi_count", `Int s.poi_count); ("dweet_queued", `Int s.dweet_queued)
    ; ("dweet_posted", `Int s.dweet_posted); ("dweet_flagged", `Int s.dweet_flagged)
    ; ("synth_count", `Int s.synth_count) ]
  |> Yojson.Basic.to_string
  |> Http_server.write_json flow 200

(* GET /api/sources: each source as /api/stats has it, plus whether the
   admin UI may remove it (it was added there). *)
let handle_sources ~workspace (c : ctx) flow =
  let added =
    Store.added_sources c.store
    |> List.filter_map (fun (w, name, _) -> if w = workspace then Some name else None)
  in
  let sources =
    sources_json ~workspace ~removable:(fun name -> List.mem name added)
      ~source_status:(workspace_sources c workspace) c.status_cache.stats_data
  in
  `Assoc
    [ ("serve_mode", `Bool c.serve_mode)
    ; ("max_upload", `Int max_upload)
    ; ("sources", `List sources)
    ]
  |> Yojson.Basic.to_string
  |> Http_server.write_json flow 200

(* GET /api/sources/files?source=NAME *)
let handle_source_files ~workspace (c : ctx) flow (req : Http_server.request) =
  let file_json (f : Store.source_file) =
    `Assoc
      [ ("name", `String f.sf_name)
      ; ("doc_id", `Int f.sf_doc_id)
      ; ("status", `String (Doc_status.to_string f.sf_status))
      ; ("posts", `Int f.sf_posts)
      ]
  in
  Store.source_files c.store ~workspace ~source:(query_value req "source")
  |> List.map file_json
  |> (fun files -> Yojson.Basic.to_string (`List files))
  |> Http_server.write_json flow 200

(* POST /api/sources/feed, the feed's URL as the body. *)
let handle_add_feed ~workspace (c : ctx) flow (req : Http_server.request) =
  (* a fragment never reaches the server; in a spec, dwitter's own
     parameters follow '#' *)
  let url =
    let url = String.trim (req.body ()) in
    match String.index_opt url '#' with
    | Some i -> String.sub url 0 i
    | None -> url
  in
  let added = function
    | Ok name -> Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [ ("name", `String name) ]))
    | Error e -> json_error flow 400 e
  in
  if url = "" || String.exists (fun c -> c = ' ' || Char.code c < 32) url then json_error flow 400 "paste the feed's link"
  else ask c flow (fun reply -> Types.Add_source { workspace; spec = "rss:" ^ url; reply }) added

(* POST /api/sources/remove?source=NAME *)
let handle_remove_source ~workspace (c : ctx) flow (req : Http_server.request) =
  let name = query_value req "source" in
  let removed = function
    | Ok () -> Http_server.write_json flow 200 {|{"ok":true}|}
    | Error e -> json_error flow 400 e
  in
  ask c flow (fun reply -> Types.Remove_source { workspace; name; reply }) removed

(* --- Accounts --- *)

(* A JSON object body's string and integer fields, as strings. *)
let json_fields (req : Http_server.request) =
  let as_string (k, v) =
    match v with
    | `String s -> Some (k, s)
    | `Int n -> Some (k, string_of_int n)
    | `Bool b -> Some (k, string_of_bool b)
    | _ -> None
  in
  match Yojson.Basic.from_string (req.body ()) with
  | `Assoc fields -> List.filter_map as_string fields
  | _ -> []
  | exception Yojson.Json_error _ -> []

let reply flow = function
  | Ok () -> Http_server.write_json flow 200 {|{"ok":true}|}
  | Error e -> json_error flow 400 e

(* --- Modes --- *)

(* GET /api/mode: the workspace's mode (null: in setup) and the library to
   start it with. *)
let handle_mode ~workspace (c : ctx) flow =
  let savers = Store.mode_savers c.store in
  (* where a library mode comes from: dwitter, or who saved it *)
  let entry (m : Mode.t) =
    let origin =
      match List.assoc_opt m.id savers with
      | Some (by, at) when not (Mode.is_built_in m.id) -> [ ("saved_by", `String by); ("saved_at", `Float at) ]
      | _ -> []
    in
    match Mode.to_json m with
    | `Assoc kv -> `Assoc (kv @ [ ("built_in", `Bool (Mode.is_built_in m.id)) ] @ origin)
    | json -> json
  in
  let mode = Option.fold ~none:`Null ~some:entry (Mode.of_workspace c.store workspace) in
  let body = `Assoc [ ("mode", mode); ("library", `List (List.map entry (Mode.library c.store))) ] in
  Http_server.write_json flow 200 (Yojson.Basic.to_string body)

(* --- The lab: a workspace in setup tries modes --- *)

(* [k], for a workspace still in setup; a started one's mode is fixed. *)
let in_setup (c : ctx) flow workspace k =
  if Store.workspace_mode c.store workspace = None then k ()
  else json_error flow 409 "the workspace has started: its mode is fixed"

(* A trial in brief: what was tried on what, and how far it got. *)
let trial_summary (c : ctx) (t : Store.trial) =
  let pending, failed = Store.trial_progress c.store t.trial_id in
  let mode = match Mode.of_string t.trial_mode with Ok m -> `String m.name | Error _ -> `Null in
  `Assoc
    [ ("id", `Int t.trial_id)
    ; ("at", `Float t.trial_at)
    ; ("by", `String t.trial_by)
    ; ("mode", mode)
    ; ("from", match Mode.of_string t.trial_mode with Ok m -> `String (Mode.from_name m.synthesis_from) | Error _ -> `Null)
    ; ("docs", `List (List.map (fun d -> `Int d) t.trial_docs))
    ; ("chunks", `Int t.trial_chunks)
    ; ("pending", `Int pending)
    ; ("failed", `Int failed)
    ; ("points", `Int (List.length (Store.trial_points c.store t.trial_id)))
    ; ("syntheses", `Int (List.length (Store.trial_syntheses c.store t.trial_id)))
    ]

(* GET /api/lab: the draft being worked on, the docs to try it on, the
   recent trials. *)
let handle_lab ~workspace (c : ctx) flow =
  let draft =
    Option.bind (Store.lab_draft c.store workspace) (fun doc -> Result.to_option (Mode.of_string doc))
    |> Option.fold ~none:`Null ~some:Mode.to_json
  in
  let lab = Store.lab_doc_ids c.store workspace in
  let doc (id, name, chunks) =
    `Assoc [ ("id", `Int id); ("name", `String name); ("chunks", `Int chunks); ("lab", `Bool (List.mem id lab)) ] in
  (* what the model is told at each stage: the draft's instructions, then the
     fixed part dwitter adds *)
  let prompts =
    match Option.bind (Store.lab_draft c.store workspace) (fun doc -> Result.to_option (Mode.of_string doc)) with
    | None -> `Null
    | Some m ->
        let prompt ins fixed = String.trim ins ^ "\n\n" ^ fixed in
        `Assoc
          [ ("compile", `String (prompt m.instructions.compile (Generate.compile_rules m.fields)))
          ; ("post", `String (prompt m.instructions.post Generate.post_format))
          ; ("synthesis", `String (prompt m.instructions.synthesis Generate.synthesis_format))
          ]
  in
  let body =
    `Assoc
      [ ("draft", draft)
      ; ("prompts", prompts)
      ; ("suggested",
         `Assoc (List.map (fun f -> (Mode.from_name f, `String (Mode.suggested_synthesis f))) [ Mode.This_document; Mode.Other_documents ]))
      ; ("docs", `List (List.map doc (Store.docs_with_text c.store workspace)))
      ; ("trials", `List (List.map (trial_summary c) (Store.workspace_trials c.store workspace)))
      ; ("max_docs", `Int Pipeline.max_trial_docs)
      ; ("paused", `Bool (Option.fold ~none:false ~some:(fun (w : Store.workspace) -> w.ws_paused) (Store.get_workspace c.store workspace)))
      ; ("instance_paused", `Bool !(c.ctl.paused))
      ]
  in
  Http_server.write_json flow 200 (Yojson.Basic.to_string body)

(* POST /api/modes {mode}: a mode into the library (from the lab, or
   imported), for those who may start workspaces; the owner may replace
   anyone's. *)
let handle_save_mode (c : ctx) flow (req : Http_server.request) (w : who) =
  let body = try Yojson.Basic.from_string (req.body ()) with Yojson.Json_error _ -> `Null in
  let json = match body with `Assoc kv -> List.assoc_opt "mode" kv | _ -> None in
  let saved =
    let ( let* ) = Result.bind in
    let* m = Option.fold ~none:(Error "send the mode") ~some:Mode.of_json json in
    let* () = Mode.save c.store ~by:w.name ~any:(w.role = Role.Owner) m in
    Ok m
  in
  match saved with
  | Ok m -> Http_server.write_json flow 200 (Yojson.Basic.to_string (Mode.to_json m))
  | Error e -> json_error flow 400 e

(* POST /api/modes/delete {id}: a saved mode out of the library. *)
let handle_delete_mode (c : ctx) flow (req : Http_server.request) (w : who) =
  let id = Option.value ~default:"" (List.assoc_opt "id" (json_fields req)) in
  reply flow (Mode.delete c.store ~by:w.name ~any:(w.role = Role.Owner) id)

(* POST /api/lab/draft {from: <library mode id>} | {mode: <a mode>}: the
   draft started from a library mode, or saved as edited (checked whole). *)
let handle_save_draft ~workspace (c : ctx) flow (req : Http_server.request) (w : who) =
  let body = try Yojson.Basic.from_string (req.body ()) with Yojson.Json_error _ -> `Null in
  let member k = match body with `Assoc kv -> List.assoc_opt k kv | _ -> None in
  let draft =
    match member "from", member "mode" with
    | Some (`String id), _ -> Option.to_result ~none:("no mode " ^ id) (Mode.find c.store id)
    | _, Some json -> Mode.of_json json
    | _ -> Error "send a mode, or the mode to start from"
  in
  match draft with
  | Error e -> json_error flow 400 e
  | Ok m ->
      let json = Mode.to_json m in
      Store.set_lab_draft c.store workspace ~by:w.name (Yojson.Basic.to_string json);
      Http_server.write_json flow 200 (Yojson.Basic.to_string json)

(* PUT /api/lab/files?file=NAME, the file as the body: a test file for this
   workspace's lab.  Kept apart from its documents (Store.add_lab_doc), its
   text read now, whatever the pipeline is doing, and deleted when the
   workspace starts.  A file with no text layer (a scan) needs OCR, which is
   the pipeline's: it is refused, saying so. *)
let handle_lab_file ~env ~workspace (c : ctx) flow (req : Http_server.request) =
  let name = Filename.basename (query_value req "file") in
  let dir = Filename.concat (Source.workspace_dir ~data_dir:c.data_dir workspace) "lab" in
  let path = Filename.concat dir name in
  let read () =
    Util.mkdir_p dir;
    Out_channel.with_open_bin path (fun oc -> req.read_body (Out_channel.output_string oc));
    let hash = Watcher.hash_file path in
    let text, how =
      if Ocr.looks_like_text path then (Ocr.read_file_text ~env path, "plaintext")
      else (Ocr.extract_text ~env ~pdf_path:path ~out_dir:(Ocr.make_work_dir ~data_dir:c.data_dir hash), "native")
    in
    if Ocr.nonws text < Ocr.min_nonws then begin
      Sys.remove path;
      Error "no text found in it (a scanned PDF needs OCR, which runs in the pipeline: add it to the workspace's Sources instead)"
    end
    else begin
      Store.save_doc_text c.store hash text how;
      Ok (Store.add_lab_doc c.store workspace ~name ~path ~hash)
    end
  in
  if name = "" || name.[0] = '.' then json_error flow 400 "a file needs a name"
  else if req.body_length = 0 then json_error flow 400 "empty file"
  else if req.body_length > max_upload then json_error flow 413 (Printf.sprintf "file too large (%s at most)" (fmt_size max_upload))
  else if Sys.file_exists path then json_error flow 409 (name ^ " is in the lab already")
  else
    match read () with
    | Ok id -> Http_server.write_json flow 201 (Printf.sprintf {|{"id":%d}|} id)
    | Error e -> json_error flow 400 e
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn ->
        (try Sys.remove path with Sys_error _ -> ());
        json_error flow 500 ("couldn't read it: " ^ error_message exn)

(* POST /api/lab/files/delete {id}: a test file out of the lab. *)
let handle_delete_lab_file ~workspace (c : ctx) flow (req : Http_server.request) =
  match int_of_string_opt (Option.value ~default:"" (List.assoc_opt "id" (json_fields req))) with
  | None -> json_error flow 400 "missing id"
  | Some id ->
      List.iter (fun p -> try Sys.remove p with Sys_error _ -> ()) (Store.delete_lab_docs ~id c.store workspace);
      Http_server.write_json flow 200 {|{"ok":true}|}

(* POST /api/lab/trial {docs: [id...], chunks: n}: the draft tried. *)
let handle_trial ~workspace (c : ctx) flow (req : Http_server.request) (w : who) =
  let body = try Yojson.Basic.from_string (req.body ()) with Yojson.Json_error _ -> `Null in
  let member k = match body with `Assoc kv -> List.assoc_opt k kv | _ -> None in
  let docs = match member "docs" with Some (`List l) -> List.filter_map (function `Int n -> Some n | _ -> None) l | _ -> [] in
  let chunks = match member "chunks" with Some (`Int n) -> n | _ -> 1 in
  let started = function
    | Ok id -> Http_server.write_json flow 200 (Printf.sprintf {|{"id":%d}|} id)
    | Error e -> json_error flow 400 e
  in
  ask c flow (fun reply -> Types.Start_trial { workspace; by = w.name; docs; chunks; reply }) started

(* POST /api/lab/trial/rerun {id, stage: "posts" | "syntheses"}: a trial's posts
   or syntheses written again, by the draft as it is now. *)
let handle_trial_rerun ~workspace (c : ctx) flow (req : Http_server.request) =
  let f = json_fields req in
  let stage = match List.assoc_opt "stage" f with Some "posts" -> Some `Posts | Some "syntheses" -> Some `Syntheses | _ -> None in
  match Option.bind (List.assoc_opt "id" f) int_of_string_opt, stage with
  | Some trial, Some stage ->
      ask c flow (fun reply -> Types.Rerun_trial { workspace; trial; stage; reply }) (reply flow)
  | _ -> json_error flow 400 "send the trial's id, and the stage: posts or syntheses"

(* GET /api/lab/trial?id=: a trial's points, each with its fields (by the
   trial's mode's labels) and its post when written. *)
let handle_trial_results ~workspace (c : ctx) flow (req : Http_server.request) =
  let trial = Option.bind (List.assoc_opt "id" req.query) int_of_string_opt |> Option.map (Store.get_trial c.store) |> Option.join in
  match trial with
  | Some t when t.trial_workspace = workspace ->
      let fields = match Mode.of_string t.trial_mode with Ok m -> m.fields | Error _ -> [] in
      let posts = Store.trial_posts c.store t.trial_id in
      let names = List.map (fun (id, name, _) -> (id, name)) (Store.docs_with_text c.store workspace) in
      let field_json (p : poi) (spec : Field.spec) =
        List.assoc_opt spec.name p.fields
        |> Option.map (fun v ->
               `Assoc
                 [ ("name", `String spec.name)
                 ; ("label", `String spec.label)
                 ; ("kind", `String (Field.kind_name spec.kind))
                 ; ("value", `String (Field.show v))
                 ])
      in
      let point (id, doc_id, chunk_idx, (p : poi)) =
        let post =
          List.assoc_opt id posts
          |> Option.fold ~none:`Null ~some:(fun (content, diagram) ->
                 `Assoc ([ ("content", `String content) ] @ Option.to_list (Option.map (fun d -> ("diagram", `String d)) diagram)))
        in
        `Assoc
          ([ ("id", `Int id)
          ; ("doc", `String (Option.value ~default:"" (List.assoc_opt doc_id names)))
          ; ("chunk", `Int chunk_idx)
          ; ("fact", `String p.fact)
          ; ("tags", `List (List.map (fun t -> `String t) p.tags))
          ; ("fields", `List (List.filter_map (field_json p) fields))
          ; ("post", post)
          ; ("doc_id", `Int doc_id)
          ]
          @ cite_json p.cite)
      in
      let points = Store.trial_points c.store t.trial_id in
      (* a synthesis, with the points it was written from *)
      let synthesis (seed, (sources, content, diagram)) =
        let source id =
          List.find_opt (fun (i, _, _, _) -> i = id) points
          |> Option.map (fun (_, doc_id, chunk, (p : poi)) ->
                 `Assoc
                   [ ("id", `Int id)
                   ; ("doc", `String (Option.value ~default:"" (List.assoc_opt doc_id names)))
                   ; ("chunk", `Int chunk)
                   ; ("fact", `String p.fact)
                   ])
        in
        `Assoc
          ([ ("seed", `Int seed)
           ; ("content", `String content)
           ; ("sources", `List (List.filter_map source sources))
           ]
          @ Option.to_list (Option.map (fun d -> ("diagram", `String d)) diagram))
      in
      let body =
        match trial_summary c t with
        | `Assoc kv ->
            `Assoc
              (kv
              @ [ ("points_list", `List (List.map point points))
                ; ("syntheses_list", `List (List.map synthesis (Store.trial_syntheses c.store t.trial_id)))
                ])
        | json -> json
      in
      Http_server.write_json flow 200 (Yojson.Basic.to_string body)
  | _ -> json_error flow 404 "no such trial"

(* A body field, parsed: Error says what was expected. *)
let parsed_field f key parse expected =
  match parse (field f key) with
  | Some v -> Ok v
  | None -> Error expected

let access_param f = parsed_field f "access" Access.of_string "access must be manager, editor or reader"
let id_param f = parsed_field f "id" int_of_string_opt "missing id"

let ( let* ) = Result.bind

(* GET /api/me: who, what across the instance, and in which workspaces *)
let handle_me (c : ctx) flow (w : who) =
  let names = Store.workspaces c.store in
  let workspace_json (id, access) =
    let (WorkspaceId n) = id in
    List.assoc_opt id names
    |> Option.map (fun name ->
           `Assoc
             [ ("id", `Int n)
             ; ("name", `String name)
             ; ("access", `String (Access.to_string access))
             (* a member (not a visitor by its visibility): may open its documents *)
             ; ("member", `Bool (Policy.allows c.store w (Policy.Open_document id)))
             ])
  in
  let workspaces =
    Policy.workspaces_of c.store (Some w)
    |> List.filter_map workspace_json
  in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc
    [ ("name", `String w.name)
    ; ("role", `String (Role.to_string w.role))
    ; ("admin_panel", `Bool (Policy.may_use_panel c.store w))
    ; ("permissions", `List (List.map (fun p -> `String (Permission.to_string p)) w.permissions))
    ; ("workspaces", `List workspaces)
    (* its password is --owner-password's, not changed here *)
    ; ("fixed_password", `Bool (w.account = None))
    ]))

(* POST /api/me/password {current, password, confirm} *)
let handle_change_password ~env (c : ctx) flow req (w : who) =
  let f = json_fields req in
  let clock = Eio.Stdenv.clock env in
  let session = get_cookie req "authId" in
  reply flow
    (Auth.change_password ~clock c.auth w ~session
       ~current:(field f "current") ~password:(field f "password") ~confirm:(field f "confirm"))

(* GET /api/users: accounts, each with its permissions, the workspaces it is
   a member of, and whether [actor] may change it; the invites [actor] may
   revoke — so the page shows only what one can do (the rules are Policy's). *)
let handle_users (c : ctx) flow (actor : who) =
  let manages = Policy.allows c.store actor Policy.Manage_users in
  let names = Store.workspaces c.store in
  let memberships =
    List.concat_map (fun (w, name) ->
        List.map (fun ((u : Store.user), access) -> (u.user_id, (w, name, access))) (Store.members c.store ~workspace:w))
      names
  in
  let strings l = `List (List.map (fun s -> `String s) l) in
  let user_json (u : Store.user) =
    let member_of =
      List.filter_map (fun (id, (WorkspaceId w, name, access)) ->
          if id = u.user_id then
            Some (`Assoc [ ("workspace", `Int w); ("name", `String name); ("access", `String (Access.to_string access)) ])
          else None)
        memberships
    in
    `Assoc
      [ ("id", `Int u.user_id)
      ; ("name", `String u.user_name)
      ; ("role", `String (Role.to_string u.user_role))
      ; ("permissions", strings (List.map Permission.to_string u.user_permissions))
      ; ("workspaces", `List member_of)
      ; ("created_at", `Float u.user_created)
      (* never the owner, nor oneself *)
      ; ("changeable", `Bool (manages && u.user_role <> Role.Owner && actor.account <> Some u.user_id))
      ]
  in
  let invite_json (i : Store.invite) =
    `Assoc
      ([ ("id", `Int i.invite_id); ("created_at", `Float i.invite_created); ("expires_at", `Float i.invite_expires) ]
       @ (match i.invite_membership with
          | Some (WorkspaceId w, access) -> [ ("workspace", `Int w); ("access", `String (Access.to_string access)) ]
          | None -> []))
  in
  let invites =
    Store.list_invites c.store
    |> List.filter (fun (i : Store.invite) -> Policy.allows c.store actor (Policy.Invite i.invite_membership))
    |> List.map invite_json
  in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc
    [ ("users", `List (List.map user_json (Store.list_users c.store)))
    ; ("invites", `List invites)
    ; ("manages_users", `Bool manages)
    ; ("resets_passwords", `Bool (Policy.allows c.store actor Policy.Reset_password))
    ; ("owner_password_account", `Bool (Auth.has_builtin_owner c.auth))
    ]))

(* POST /api/users/{add,permissions,password,delete}, /api/invites{,/delete}:
   JSON bodies; [actor] is who asks (Policy decides what they may do). *)
let handle_user_action (c : ctx) flow req (actor : who) action =
  let f = json_fields req in
  let auth = c.auth in
  (* with "workspace" and "access": the account joins that workspace too *)
  let membership () =
    match int_of_string_opt (field f "workspace") with
    | None -> Ok None
    | Some w ->
        let* access = access_param f in
        Ok (Some (WorkspaceId w, access))
  in
  match action with
  | `Add ->
      reply flow
        (Auth.add_user auth actor ~name:(String.trim (field f "name")) ~password:(field f "password")
         |> Result.map ignore)
  | `Permissions ->
      (* "permissions": their names, comma-separated; none is "" *)
      reply flow
        (let* id = id_param f in
         Auth.set_permissions auth actor ~id (Permission.list_of_string (field f "permissions")))
  | `Password ->
      reply flow
        (let* id = id_param f in
         Auth.reset_password auth actor ~id ~password:(field f "password"))
  | `Delete ->
      reply flow
        (let* id = id_param f in
         Auth.delete_user auth actor ~id)
  | `Invite ->
      (match
         let* membership = membership () in
         Option.iter (fun (w, _) -> about w) membership;
         Auth.create_invite auth actor ?membership ()
       with
       | Ok token ->
           Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [ ("link", `String ("/invite?token=" ^ token)) ]))
       | Error e -> json_error flow 400 e)
  | `Delete_invite ->
      reply flow
        (let* id = id_param f in
         Auth.delete_invite auth actor ~id)

(* --- Workspaces --- *)

let workspace_param f =
  let* id = id_param f in
  Ok (WorkspaceId id)

(* Run [k] if [actor] may do [action] (Policy); else 403, saying why. *)
let if_allowed (c : ctx) flow actor action k =
  match Policy.check c.store actor action with
  | Ok () -> k ()
  | Error e -> json_error flow 403 e

(* --- A source document, opened --- *)

(* GET /api/doc?id=: the document's own file, for its workspace's members
   (Policy.Open_document), recorded in the audit log.  Shown in the browser
   only when that is safe — a PDF (opened at #page=N), plain text; anything
   else (an article's HTML could run script as dwitter) is downloaded. *)
let handle_open_doc ~env (c : ctx) flow (req : Http_server.request) (w : who) =
  let doc = Option.bind (doc_id_param req) (fun id -> Option.map (fun d -> (id, d)) (Store.get_doc_by_id c.store id)) in
  match doc with
  | None -> json_error flow 404 "no such document"
  | Some (id, d) ->
      let workspace = Option.value ~default:default_workspace (Store.doc_workspace c.store id) in
      about workspace;
      if_allowed c flow w (Policy.Open_document workspace) (fun () ->
        if not (Sys.file_exists d.file_path) then
          json_error flow 404 "its file isn't kept on this server (a copy from S3 or a feed, cleaned up): open it at its source"
        else
          let name = Filename.basename d.file_name in
          let shown, kind =
            match String.lowercase_ascii (Filename.extension d.file_path) with
            | ".pdf" -> (true, "application/pdf")
            | ".txt" | ".md" -> (true, "text/plain; charset=utf-8")
            | _ -> (false, "application/octet-stream")
          in
          let disposition = Printf.sprintf "%s; filename=\"%s\"" (if shown then "inline" else "attachment")
              (String.map (fun ch -> if ch = '"' || Char.code ch < 32 then '_' else ch) name) in
          Http_server.write_file flow Eio.Path.(Eio.Stdenv.fs env / d.file_path)
            ~headers:
              [ ("Content-Type", kind)
              ; ("Content-Disposition", disposition)
              ; ("X-Content-Type-Options", "nosniff")
              ; ("Content-Security-Policy", "sandbox")
              ; ("Cache-Control", "private, no-store")
              ])

(* GET /api/workspaces: the workspaces [actor] may see, and deleted ones
   (restorable until purge_at) it runs; [manageable]: it runs it (members,
   visibility, deleting). *)
let handle_workspaces (c : ctx) flow (actor : who) =
  let runs w = Policy.allows c.store actor (Policy.Run_workspace w) in
  let deletion_json (w : Store.workspace) =
    match w.ws_deleted_at with
    | Some t -> [ ("deleted_at", `Float t); ("purge_at", `Float (t +. Workspace.undo_window)) ]
    | None -> []
  in
  (* the mode it was started with; null: in setup *)
  let mode_summary ws =
    Mode.of_workspace c.store ws
    |> Option.fold ~none:`Null ~some:(fun (m : Mode.t) -> `Assoc [ ("id", `String m.id); ("name", `String m.name) ])
  in
  let workspace_json ((w : Store.workspace), docs) =
    let (WorkspaceId id) = w.ws_id in
    `Assoc
      ([ ("id", `Int id)
       ; ("name", `String w.ws_name)
       ; ("docs", `Int docs)
       ; ("legal_hold", `Bool w.ws_legal_hold)
       ; ("visibility", `String (Visibility.to_string w.ws_visibility))
       ; ("weight", `Int w.ws_weight)
       ; ("paused", `Bool w.ws_paused)
       ; ("strategy", `String (strategy_name w.ws_strategy))
       ; ("delivery", `String (delivery_name w.ws_delivery))
       ; ("manageable", `Bool (runs w.ws_id))
       ; ("default", `Bool (w.ws_id = default_workspace))
       ; ("mode", mode_summary w.ws_id)
       ]
       @ deletion_json w)
  in
  let seen ((w : Store.workspace), _) =
    if w.ws_deleted_at = None then Policy.access c.store (Some actor) w.ws_id <> None
    else runs w.ws_id
  in
  let workspaces =
    Store.all_workspaces c.store
    |> List.filter seen
    |> List.map workspace_json
  in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [ ("workspaces", `List workspaces) ]))

(* POST /api/workspaces/{add,delete,restore,hold,visibility,weight,pause,
   strategy,delivery}: JSON bodies, "id" the workspace.  Adding, deleting
   and restoring start or stop sources: the pipeline does them. *)
let handle_workspace_action (c : ctx) flow req (actor : who) action =
  let f = json_fields req in
  let run w = Policy.Run_workspace w in
  let on_workspace need k =
    match workspace_param f with
    | Error e -> json_error flow 400 e
    | Ok w ->
        about w;
        if_allowed c flow actor (need w) (fun () -> k w)
  in
  (* a setting from the body, set if it parses *)
  let set_setting key parse expected set =
    on_workspace run (fun w ->
      reply flow
        (let* value = parsed_field f key parse expected in
         set c.store w value))
  in
  let pipeline command workspace =
    ask c flow (fun reply -> command workspace reply) (reply flow)
  in
  let create () =
    let created = function
      | Ok (WorkspaceId id as w) ->
          about w;
          (* the creator runs it; it was made just now, so this holds *)
          Policy.creator_member actor
          |> Option.iter (fun user -> ignore (Workspace.set_member c.store w ~user Access.Manager));
          Http_server.write_json flow 200 (Printf.sprintf {|{"id":%d}|} id)
      | Error e ->
          json_error flow 400 e
    in
    ask c flow (fun reply -> Types.Create_workspace { name = field f "name"; reply }) created
  in
  match action with
  | `Add ->
      if_allowed c flow actor Policy.Create_workspace create
  | `Delete ->
      on_workspace run (pipeline (fun workspace reply -> Types.Delete_workspace { workspace; reply }))
  | `Restore ->
      on_workspace run (pipeline (fun workspace reply -> Types.Restore_workspace { workspace; reply }))
  | `Clone ->
      (* a new workspace from one its creator runs; they run the new one *)
      let cloned = function
        | Ok ((WorkspaceId id as w), failed) ->
            about w;
            Policy.creator_member actor
            |> Option.iter (fun user -> ignore (Workspace.set_member c.store w ~user Access.Manager));
            Http_server.write_json flow 200
              (Yojson.Basic.to_string (`Assoc [ ("id", `Int id); ("not_carried", `List (List.map (fun e -> `String e) failed)) ]))
        | Error e -> json_error flow 400 e
      in
      on_workspace run (fun from ->
        if_allowed c flow actor Policy.Create_workspace (fun () ->
          ask c flow (fun reply -> Types.Clone_workspace { from; name = field f "name"; reply }) cloned))
  | `Start ->
      let started = function
        | Ok n -> Http_server.write_json flow 200 (Printf.sprintf {|{"queued":%d}|} n)
        | Error e -> json_error flow 400 e
      in
      on_workspace run (fun workspace ->
        (* a library mode by its id; "draft": the workspace's lab draft *)
        let mode = if field f "draft" = "true" then `Draft else `Library (field f "mode") in
        ask c flow (fun reply -> Types.Start_workspace { workspace; mode; reply }) started)
  | `Visibility ->
      set_setting "visibility" Visibility.of_string "visibility must be private, internal or public"
        Workspace.set_visibility
  | `Strategy ->
      set_setting "strategy" strategy_of_string "strategy must be spread, random or synthesis"
        Workspace.set_strategy
  | `Delivery ->
      set_setting "delivery" delivery_of_string "delivery must be drip or at_once"
        Workspace.set_delivery
  | `Pause ->
      (* resumed, its tasks can be taken again: the pipeline's runners look anew *)
      on_workspace run (fun w ->
        let on = field f "on" = "true" in
        let result = Workspace.set_paused c.store w on in
        if result = Ok () && not on && not c.serve_mode then
          Eio.Stream.add c.ctl.commands Types.Workspace_resumed;
        reply flow result)
  | `Weight ->
      (* the pipeline's turns are the instance's to share out *)
      on_workspace (fun _ -> Policy.Run_instance) (fun w ->
        reply flow
          (let* n = parsed_field f "weight" int_of_string_opt "weight must be a number" in
           Workspace.set_weight c.store w n))
  | `Hold ->
      on_workspace (fun _ -> Policy.Hold_workspace) (fun w ->
        reply flow (Workspace.set_legal_hold c.store w (field f "on" = "true")))

(* GET /api/workspaces/members?id= *)
let handle_members (c : ctx) flow req (actor : who) =
  let member_json ((u : Store.user), access) =
    `Assoc
      [ ("id", `Int u.user_id)
      ; ("name", `String u.user_name)
      ; ("access", `String (Access.to_string access))
      ]
  in
  match Option.bind (List.assoc_opt "id" req.Http_server.query) int_of_string_opt with
  | None ->
      json_error flow 400 "missing id"
  | Some id ->
      let workspace = WorkspaceId id in
      if_allowed c flow actor (Policy.Run_workspace workspace) (fun () ->
        let members = List.map member_json (Store.members c.store ~workspace) in
        Http_server.write_json flow 200 (Yojson.Basic.to_string (`List members)))

(* POST /api/workspaces/members/{set,remove} {id, user, access} *)
let handle_member_action (c : ctx) flow req (actor : who) action =
  let f = json_fields req in
  let change workspace user =
    match action with
    | `Set ->
        let* access = access_param f in
        Workspace.set_member c.store workspace ~user access
    | `Remove ->
        Workspace.remove_member c.store workspace ~user
  in
  match workspace_param f, int_of_string_opt (field f "user") with
  | Error e, _ ->
      json_error flow 400 e
  | _, None ->
      json_error flow 400 "missing user"
  | Ok workspace, Some user ->
      about workspace;
      if_allowed c flow actor (Policy.Run_workspace workspace) (fun () ->
        reply flow (change workspace user))

let write_value flow json = Http_server.write_json flow 200 (Yojson.Basic.to_string json)

let handle_filter_search ~workspace ~store ~filter_cache flow (req : Http_server.request) =
  let hits = Store.search_filters store ~cache:filter_cache ~workspace ~source_label:Source.label ~query:(query_value req "q") in
  let strings l = `List (List.map (fun s -> `String s) l) in
  write_value flow
    (`Assoc
      [ ("docs", strings hits.hit_docs)
      ; ("tags", strings hits.hit_tags)
      ; ("sources", strings hits.hit_sources)
      ])

let handle_random ~workspace ~store flow =
  match Store.random_feed_item ~workspace store with
  | None -> Http_server.write_json flow 200 "null"
  | Some fi -> Http_server.write_json flow 200 (feed_item_to_json store fi)

(* ?id=&type= (dweet by default): the feed item, if there is one *)
let item_param store (req : Http_server.request) =
  let item_type = Option.value ~default:"dweet" (List.assoc_opt "type" req.query) in
  match Option.bind (List.assoc_opt "id" req.query) int_of_string_opt with
  | Some id when id > 0 -> Store.get_item_by_id store id item_type
  | _ -> None

let handle_logs ~get_logs flow =
  let entry e = `Assoc [ ("doc", `String e.log_doc); ("tag", `String e.log_tag); ("msg", `String e.log_msg) ] in
  write_value flow (`List (List.map entry (get_logs ())))

let handle_leaderboard ~status_cache flow =
  let row (r : Store.leaderboard_row) =
    `Assoc
      [ ("name", `String (r.lb_name |> Filename.basename |> Filename.remove_extension))
      ; ("total", `Int r.lb_total)
      ; ("kinds", `Assoc (List.map (fun (kind, n) -> (kind, `Int n)) r.lb_kinds))
      ]
  in
  write_value flow (`List (List.map row status_cache.leaderboard))

let handle_flag (c : ctx) ~store flow (req : Http_server.request) =
  match Option.bind (List.assoc_opt "id" req.query) int_of_string_opt with
  | Some id when id > 0 ->
      Store.flag_dweet store id (String.trim (req.body ()));
      (* The flag is stored; outside serve mode, have the pipeline act on it
         now (otherwise it is picked up at the next pipeline start). *)
      if c.serve_mode then Http_server.write_json flow 200 {|{"ok":true}|}
      else send_command c flow Types.Recompile_flagged
  | _ ->
      Http_server.write_json flow 400 {|{"error":"missing id"}|}

let handle_post_now ~workspace (c : ctx) flow =
  if c.post_now workspace then Http_server.write_json flow 200 {|{"ok":true}|}
  else Http_server.write_json flow 200 {|{"ok":false,"reason":"empty"}|}

let set_paused ~paused flow on =
  paused := on;
  Printf.printf "  *** %s ***\n%!" (if on then "paused" else "resumed");
  Http_server.write_json flow 200 (Printf.sprintf {|{"paused":%b}|} on)

let handle_pause ~paused flow = set_paused ~paused flow true
let handle_resume ~paused flow = set_paused ~paused flow false
let handle_paused ~paused flow = Http_server.write_json flow 200 (Printf.sprintf {|{"paused":%b}|} !paused)

let handle_reset_feed ~workspace ~store flow =
  Store.reset_feed store ~workspace;
  Printf.printf "  *** feed reset ***\n%!";
  Http_server.write_json flow 200 {|{"ok":true}|}

(* [path] with its percent-escapes decoded (an invalid one is left as is). *)
let percent_decode path =
  let n = String.length path in
  let out = Buffer.create n in
  let rec go i =
    if i < n then
      let escaped = if path.[i] = '%' && i + 2 < n then int_of_string_opt ("0x" ^ String.sub path (i + 1) 2) else None in
      match escaped with
      | Some code ->
          Buffer.add_char out (Char.chr code);
          go (i + 3)
      | None ->
          Buffer.add_char out path.[i];
          go (i + 1)
  in
  go 0;
  Buffer.contents out

(* Map a request path to a file under the web dir, or None if it could
   escape it.  Percent-escapes are decoded first (so "%2e%2e" and an encoded
   "/" are caught); any segment starting with '.' (".", "..", dotfiles) is
   refused, as are backslashes and NULs.  "/" serves index.html. *)
let static_path path =
  let segments =
    percent_decode path
    |> String.split_on_char '/'
    |> List.filter (( <> ) "")
  in
  let unsafe segment = segment.[0] = '.' || String.contains segment '\\' || String.contains segment '\000' in
  if segments = [] then Some "index.html"
  else if List.exists unsafe segments then None
  else Some (String.concat "/" segments)

let embedded = lazy (Hashtbl.of_seq (List.to_seq Web_assets.files))

(* From the web dir on disk when one is given (to work on the UI without
   rebuilding), else from the copy compiled into the binary. *)
let handle_static ~env ~web_dir flow path =
  let found safe content =
    Http_server.write_response flow 200 content ~headers:[ ("Content-Type", Http_server.content_type safe) ]
  in
  let load safe =
    match web_dir with
    | None -> Hashtbl.find_opt (Lazy.force embedded) safe
    | Some dir ->
        (try Some (Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / Filename.concat dir safe)) with _ -> None)
  in
  let not_found () = Http_server.write_response flow 404 "Not Found" in
  match static_path path with
  | None -> not_found ()
  | Some safe ->
      (match load safe with
       | Some content -> found safe content
       | None -> not_found ())

(* GET /api/audit?workspace=<id>|all[&before=<entry id>][&limit=][&format=csv]:
   a workspace's entries, for the owner and its managers, or everyone's, for
   the owner; newest first.  As CSV it is an export, and recorded as one. *)
let handle_audit (c : ctx) flow (req : Http_server.request) (actor : who) =
  let query key = List.assoc_opt key req.query in
  let int_query key = Option.bind (query key) int_of_string_opt in
  let as_csv = query "format" = Some "csv" in
  (* whose entries, and the right that takes *)
  let scope =
    match query "workspace" with
    | Some "all" ->
        Ok (`All, Policy.Run_instance)
    | Some w ->
        (match int_of_string_opt w with
         | Some n -> Ok (`Workspace (WorkspaceId n), Policy.Run_workspace (WorkspaceId n))
         | None -> Error "workspace must be an id or all")
    | None ->
        Error "missing workspace"
  in
  let entry_json (e : Store.audit_entry) =
    let workspace =
      match e.au_workspace with
      | Some (WorkspaceId n, name) -> [ ("workspace", `Int n); ("workspace_name", `String name) ]
      | None -> []
    in
    `Assoc
      ([ ("id", `Int e.au_id)
       ; ("at", `Float e.au_at)
       ; ("actor", `String e.au_actor)
       ; ("action", `String e.au_action)
       ; ("label", `String (Activity.label e.au_action))
       ; ("target", `String e.au_target)
       ; ("outcome", `String e.au_outcome)
       ; ("detail", `String e.au_detail)
       ]
       @ workspace)
  in
  let export scope entries =
    let workspace =
      match scope with
      | `Workspace w -> Some w
      | `All -> None
    in
    let target = Printf.sprintf "%d entries" (List.length entries) in
    record c ~who:actor ?workspace ~activity:Activity.export_audit ~target Audit.Done;
    Http_server.write_response flow 200 (Audit.csv entries)
      ~headers:
        [ ("Content-Type", "text/csv; charset=utf-8")
        ; ("Content-Disposition", "attachment; filename=\"dwitter-audit.csv\"")
        ]
  in
  let answer scope () =
    let limit =
      if as_csv then max_int
      else min 200 (Option.value ~default:50 (int_query "limit"))
    in
    let entries = Store.audit_entries c.store ~scope ?before:(int_query "before") ~limit () in
    if as_csv then export scope entries
    else Http_server.write_json flow 200 (Yojson.Basic.to_string (`List (List.map entry_json entries)))
  in
  match scope with
  | Error e -> json_error flow 400 e
  | Ok (scope, need) -> if_allowed c flow actor need (answer scope)

(* Who may do what:
   - a workspace's feed (its page and read APIs): who may read it — its
     members, and others as its visibility allows (Policy.access);
   - its uploads and flags: its editors; its sources and pipeline: its
     managers;
   - the instance (stats, logs, pausing it all, weights): the owner;
   - one's own profile: anyone signed in;
   - the admin panel: whoever manages accounts or edits a workspace;
     which accounts and members they may change is Policy's.
   Refused: an API answers 401 (sign in) / 403 (not allowed, or no owner
   yet) / 404 (an item not to be seen); a page redirects to /setup or
   /login. *)
let route ~env (c : ctx) flow (req : Http_server.request) =
  let who = Auth.who c.auth ~session:(get_cookie req "authId") ~bearer:(bearer_token req) in
  let has_users = Auth.has_users c.auth in
  (* The workspace the request is about: ?workspace=<id>, else the caller's
     own (Policy.home).  Resolved once, here: the guard checks it and the
     handler serves it. *)
  let workspace =
    match Option.bind (List.assoc_opt "workspace" req.query) int_of_string_opt with
    | Some n -> WorkspaceId n
    | None -> Policy.home who
  in
  let panel =
    match who with
    | Some w when Policy.may_use_panel c.store w -> Some w
    | _ -> None
  in

  (* Refusing: an API answers 401 or 403, a page redirects. *)
  let deny_api ?(why = "not allowed") () =
    match who with
    | _ when not has_users -> json_error flow 403 "no owner yet: open /admin to set one up"
    | None -> json_error flow 401 "sign in first"
    | Some _ -> json_error flow 403 why
  in
  let deny_page () =
    let target =
      if not has_users then "/setup"
      else if who = None then "/login"
      else "/"
    in
    Http_server.write_redirect flow target
  in

  (* The guards: each runs [f] (given the account, for those that need it)
     or refuses. *)
  let panel_api f =
    match panel with
    | Some w -> f w
    | None -> deny_api ()
  in
  let panel_page f = if panel <> None then f () else deny_page () in
  let signed_in_api f =
    match who with
    | Some w -> f w
    | None -> deny_api ()
  in
  let signed_in_page f = if who <> None then f () else deny_page () in
  let instance_api f =
    match Option.map (fun w -> Policy.check c.store w Policy.Run_instance) who with
    | Some (Ok ()) -> f ()
    | Some (Error why) -> deny_api ~why ()
    | None -> deny_api ()
  in

  (* [need] access to a workspace: the one asked about, a doc's, an item's *)
  let allows need ws =
    match Policy.access c.store who ws with
    | Some a -> Access.at_least a need
    | None -> false
  in
  let in_ws need ws f =
    about ws;
    if allows need ws then f ()
    else deny_api ~why:(Printf.sprintf "this needs %s access to the workspace" (Access.to_string need)) ()
  in
  let in_workspace need f = in_ws need workspace f in
  let on_doc need f =
    match Option.bind (doc_id_param req) (Store.doc_workspace c.store) with
    | Some ws -> in_ws need ws f
    | None -> json_error flow 404 "no such doc"
  in
  (* an item one may not read is not found, as if there were none *)
  let on_item need f =
    match item_param c.store req with
    | Some fi when allows Access.Reader fi.fi_workspace -> in_ws need fi.fi_workspace (fun () -> f fi)
    | _ -> json_error flow 404 "not found"
  in

  let page file = handle_static ~env ~web_dir:c.web_dir flow file in
  (* The feed page, for a workspace one may read; without ?workspace=, the
     first one may read. *)
  let feed_page () =
    let named = List.mem_assoc "workspace" req.query in
    let readable = Policy.workspaces_of c.store who in
    if allows Access.Reader workspace then page "/index.html"
    else
      match readable, who with
      | (WorkspaceId n, _) :: _, _ when not named ->
          Http_server.write_redirect flow (Printf.sprintf "/?workspace=%d" n)
      | _, None ->
          deny_page ()
      | _, Some _ when panel <> None ->
          Http_server.write_redirect flow "/admin"
      | _, Some _ ->
          Http_server.write_response flow 403
            "You can't read this workspace. Ask its manager to add you, or sign in as someone else (/logout)."
  in
  let open Access in
  let dispatch () = match req.meth, req.path with
  (* A workspace's feed: for whoever may read it *)
  | "GET",  ("/" | "/index.html") -> feed_page ()
  | "GET",  "/api/feed"          -> in_workspace Reader (fun () -> handle_feed ~workspace          ~store:c.store flow req)
  | "GET",  "/api/stream"        -> in_workspace Reader (fun () -> handle_sse ~workspace           ~store:c.store c.broker flow req)
  | "GET",  "/api/random"        -> in_workspace Reader (fun () -> handle_random ~workspace        ~store:c.store flow)
  | "GET",  "/api/filter-search" -> in_workspace Reader (fun () -> handle_filter_search ~workspace ~store:c.store ~filter_cache:c.filter_cache flow req)
  | "GET",  "/api/item"          -> on_item Reader (fun fi -> Http_server.write_json flow 200 (feed_item_to_json c.store fi))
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
  | "POST", "/api/users/permissions" -> panel_api (fun w -> handle_user_action c flow req w `Permissions)
  | "POST", "/api/users/password" -> panel_api (fun w -> handle_user_action c flow req w `Password)
  | "POST", "/api/users/delete" -> panel_api (fun w -> handle_user_action c flow req w `Delete)
  | "GET",  "/api/workspaces"   -> panel_api (handle_workspaces c flow)
  | "POST", "/api/workspaces/add"     -> panel_api (fun w -> handle_workspace_action c flow req w `Add)
  | "POST", "/api/workspaces/delete"  -> panel_api (fun w -> handle_workspace_action c flow req w `Delete)
  | "POST", "/api/workspaces/restore" -> panel_api (fun w -> handle_workspace_action c flow req w `Restore)
  | "POST", "/api/workspaces/hold"    -> panel_api (fun w -> handle_workspace_action c flow req w `Hold)
  | "POST", "/api/workspaces/visibility" -> panel_api (fun w -> handle_workspace_action c flow req w `Visibility)
  | "POST", "/api/workspaces/weight" -> panel_api (fun w -> handle_workspace_action c flow req w `Weight)
  | "POST", "/api/workspaces/pause"  -> panel_api (fun w -> handle_workspace_action c flow req w `Pause)
  | "POST", "/api/workspaces/strategy" -> panel_api (fun w -> handle_workspace_action c flow req w `Strategy)
  | "POST", "/api/workspaces/delivery" -> panel_api (fun w -> handle_workspace_action c flow req w `Delivery)
  | "POST", "/api/workspaces/start"    -> panel_api (fun w -> handle_workspace_action c flow req w `Start)
  | "POST", "/api/workspaces/clone"    -> panel_api (fun w -> handle_workspace_action c flow req w `Clone)
  (* The library: shaped by those who may start workspaces *)
  | "POST", "/api/modes"        -> panel_api (fun w -> if_allowed c flow w Policy.Save_mode (fun () -> handle_save_mode c flow req w))
  | "POST", "/api/modes/delete" -> panel_api (fun w -> if_allowed c flow w Policy.Save_mode (fun () -> handle_delete_mode c flow req w))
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

  | "POST", "/api/pause"        -> instance_api (fun () -> handle_pause        ~paused:c.ctl.paused flow)
  | "POST", "/api/resume"       -> instance_api (fun () -> handle_resume       ~paused:c.ctl.paused flow)

  | "POST", "/api/retry" when not (List.mem_assoc "id" req.query) -> instance_api (fun () -> handle_retry c flow req)
  (* A workspace's pipeline and feed: its managers *)
  | "POST", "/api/post"         -> in_workspace Manager (fun () -> handle_post_now ~workspace c flow)
  | "POST", "/api/reset-feed"   -> in_workspace Manager (fun () -> handle_reset_feed ~workspace ~store:c.store flow)
  | "GET",  "/api/jobs"         -> in_workspace Manager (fun () -> handle_jobs ~workspace ~status_cache:c.status_cache ~llm_active_docs:c.ctl.llm_active_docs ~serve_mode:c.serve_mode flow)
  | "POST", "/api/bump"         -> on_doc Manager (fun () -> handle_boost c flow req Boost.Up)
  | "POST", "/api/drop"         -> on_doc Manager (fun () -> handle_boost c flow req Boost.Down)
  | "POST", "/api/reset-boost"  -> on_doc Manager (fun () -> handle_boost c flow req Boost.Normal)
  | "POST", "/api/retry"        -> on_doc Manager (fun () -> handle_retry c flow req)
  (* Its sources: listed and uploaded to by editors, changed by managers *)
  | "GET",  "/api/sources"       -> in_workspace Editor  (fun () -> handle_sources ~workspace c flow)
  | "GET",  "/api/sources/files" -> in_workspace Editor  (fun () -> handle_source_files ~workspace c flow req)
  | "PUT",  "/api/sources/upload" -> in_workspace Editor (fun () -> handle_upload ~workspace c flow req)
  | "POST", "/api/sources/feed"  -> in_workspace Manager (fun () -> handle_add_feed ~workspace c flow req)
  | "POST", "/api/sources/remove" -> in_workspace Manager (fun () -> handle_remove_source ~workspace c flow req)
  (* Its mode: seen by its editors; started, once, by its managers *)
  | "GET",  "/api/mode"           -> in_workspace Editor (fun () -> handle_mode ~workspace c flow)
  | "GET",  "/api/doc"            -> signed_in_api (fun w -> handle_open_doc ~env c flow req w)
  (* Its lab: its managers', while it is in setup *)
  | "GET",  "/api/workspace-stats" -> in_workspace Manager (fun () -> handle_workspace_stats ~workspace c flow)
  | "GET",  "/api/lab"            -> in_workspace Manager (fun () -> handle_lab ~workspace c flow)
  | "POST", "/api/lab/draft"      -> signed_in_api (fun w -> in_workspace Manager (fun () -> in_setup c flow workspace (fun () -> handle_save_draft ~workspace c flow req w)))
  | "POST", "/api/lab/trial"      -> signed_in_api (fun w -> in_workspace Manager (fun () -> in_setup c flow workspace (fun () -> handle_trial ~workspace c flow req w)))
  | "GET",  "/api/lab/trial"      -> in_workspace Manager (fun () -> handle_trial_results ~workspace c flow req)
  | "PUT",  "/api/lab/files"      -> signed_in_api (fun _ -> in_workspace Manager (fun () -> in_setup c flow workspace (fun () -> handle_lab_file ~env ~workspace c flow req)))
  | "POST", "/api/lab/files/delete" -> signed_in_api (fun _ -> in_workspace Manager (fun () -> in_setup c flow workspace (fun () -> handle_delete_lab_file ~workspace c flow req)))
  | "POST", "/api/lab/trial/rerun" -> signed_in_api (fun _ -> in_workspace Manager (fun () -> in_setup c flow workspace (fun () -> handle_trial_rerun ~workspace c flow req)))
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
  (* A change goes in the audit log with how it went, unless Activity says
     it's routine or logged by its handler. *)
  let record activity answer subject =
    let fields = if req.meth = "POST" then json_fields req else [] in
    let text =
      if List.mem req.path [ "/api/flag"; "/api/sources/feed" ] then Some (String.trim (req.body ()))
      else None
    in
    Audit.record_request c.store ~who ~activity ~req ~subject ~fields ~text answer
  in
  match Activity.logged_request ~meth:req.meth ~path:req.path with
  | None -> dispatch ()
  | Some activity ->
    let outcome = ref (None, None) in
    let run () = outcome := Audit.with_subject (fun () -> Http_server.answered dispatch) in
    (* reading the body to describe the change can fail (the client went
       away); nothing may escape a [finally] *)
    let record_safely () =
      let answer, subject = !outcome in
      try record activity answer subject with
      | e -> Printf.eprintf "audit: %s %s not recorded: %s\n%!" req.meth req.path (Printexc.to_string e)
    in
    Fun.protect run ~finally:record_safely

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
  if not c.serve_mode && !(c.ctl.paused) then
    Printf.printf "The pipeline starts paused: nothing runs until the owner resumes it in the admin panel.\n%!";
  Http_server.run ~env ~sw ~port:cfg.port (make_handler ~env c)
