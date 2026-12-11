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

(* Accounts.  A request is from a signed-in account (a session cookie) or a
   bot (Authorization: Bearer with an API token); what it may do follows its
   role (Types.Role).

   Accounts are kept, hashed, in the database; --owner-password adds an
   owner stored nowhere.  Until there is an owner, /admin asks for one
   together with a setup code printed in the server's log, so only someone
   who can read the log can claim the instance.  Sign-ins and password
   checks are serialised and each failure costs a second, capping guessing
   at ~1/s.  Sessions expire after [ttl] and end on sign-out. *)
module Auth = struct
  (* Who a request is from.  [account]: the stored account; None for the
     built-in owner of --owner-password and for bots' API tokens, which are
     stored nowhere (a bot has an admin's rights). *)
  type who = { account : int option; name : string; role : Role.t }

  type t = {
    store          : Store.t;
    owner_password : string option;   (* --owner-password, hashed *)
    dummy_hash     : string;          (* checked for unknown names: same cost *)
    setup_code     : string;
    api_tokens     : string list;
    sessions       : (string, int option * float) Hashtbl.t;
                     (* token -> (account (None: the built-in owner), expiry) *)
    lock           : Eio.Mutex.t;
  }

  let ttl        = 24. *. 3600.
  let invite_ttl = 7. *. 86400.
  let iterations = 200_000
  let min_length = 8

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

  let builtin_owner = { account = None; name = "owner"; role = Role.Owner }
  let bot           = { account = None; name = "bot"; role = Role.Admin }

  let create ~store ~password ~api_tokens =
    { store; api_tokens;
      owner_password = (if password <> "" then Some (hash_password password) else None);
      dummy_hash = hash_password (Util.random_hex 8);
      setup_code = Util.random_hex 6;
      sessions = Hashtbl.create 8; lock = Eio.Mutex.create () }

  let has_users t = t.owner_password <> None || Store.count_users t.store > 0
  let setup_code t = t.setup_code
  let who_of (u : Store.user) = { account = Some u.user_id; name = u.user_name; role = u.user_role }
  let is_builtin_owner t name =
    t.owner_password <> None && String.lowercase_ascii name = builtin_owner.name

  let start_session t (w : who) =
    let now = Unix.gettimeofday () in
    Hashtbl.filter_map_inplace (fun _ ((_, exp) as s) -> if exp > now then Some s else None) t.sessions;
    let token = Util.random_hex 32 in
    Hashtbl.replace t.sessions token (w.account, now +. ttl);
    token

  let end_session t token = Hashtbl.remove t.sessions token

  (* An account's sessions, but [except] (theirs, when they changed their
     own password): signed out everywhere else. *)
  let end_sessions_of ?except t id =
    Hashtbl.filter_map_inplace (fun token ((account, _) as s) ->
      if account = Some id && Some token <> except then None else Some s) t.sessions

  (* The account a request comes from, looked up anew each time: a role
     changed or an account deleted takes effect at once. *)
  let who t (req : Http_server.request) =
    let from_session = match get_cookie req "authId" with
      | None -> None
      | Some token ->
        match Hashtbl.find_opt t.sessions token with
        | Some (Some id, exp) when exp > Unix.gettimeofday () -> Option.map who_of (Store.get_user t.store id)
        | Some (None, exp) when exp > Unix.gettimeofday () && t.owner_password <> None -> Some builtin_owner
        | _ -> None in
    match from_session, bearer_token req with
    | Some w, _ -> Some w
    | None, Some token when List.exists (ct_equal token) t.api_tokens -> Some bot
    | None, _ -> None

  (* Hashing runs in a system thread, so other requests are served meanwhile.
     A check of a password someone types runs under the lock, and a wrong one
     costs a second: guessing is slow.  A new password is hashed first, and
     only then is the account checked and written, with no wait in between —
     so two requests can't both pass the check (two owners, an invite used
     twice). *)
  let check_slowly ~clock t attempt =
    with_mutex t.lock (fun () ->
      let r = Eio_unix.run_in_systhread attempt in
      (match r with Ok _ -> () | Error _ -> Eio.Time.sleep clock 1.0);
      r)

  let hash_off_loop password = Eio_unix.run_in_systhread (fun () -> hash_password password)

  let ( let* ) = Result.bind

  let check_name t name =
    let ok c = match c with 'a'..'z' | 'A'..'Z' | '0'..'9' | '.' | '_' | '-' -> true | _ -> false in
    if name = "" || String.length name > 32 || not (String.for_all ok name) then
      Error "a name is 1 to 32 letters, digits, '.', '_' or '-'"
    else if is_builtin_owner t name then Error "the name owner is the --owner-password account"
    else Ok ()

  let check_password ~password ~confirm =
    if String.length password < min_length then
      Error (Printf.sprintf "a password needs at least %d characters" min_length)
    else if password <> confirm then Error "the two passwords differ"
    else Ok ()

  (* A new account: name and password checked, the password hashed, then
     [ready] (checked again after the hashing) and the write, together. *)
  let create_account t ~name ~role ~password ~confirm ~ready =
    let* () = check_name t name in
    let* () = check_password ~password ~confirm in
    let hash = hash_off_loop password in
    let* () = ready () in
    match Store.add_user t.store ~name ~role ~password_hash:hash with
    | Some id -> Ok { account = Some id; name; role }
    | None -> Error "that name is taken"

  let login ~clock t ~name ~password =
    if not (has_users t) then Error `No_users
    else
      let account = if is_builtin_owner t name then Option.map (fun h -> (builtin_owner, h)) t.owner_password
        else Option.map (fun (u, h) -> (who_of u, h)) (Store.user_login t.store name) in
      check_slowly ~clock t (fun () -> match account with
        | Some (w, h) when matches h password -> Ok w
        | Some _ -> Error `Wrong
        | None -> ignore (matches t.dummy_hash password); Error `Wrong)

  (* The owner, chosen on the first visit; the setup code printed at
     startup proves it is whoever runs the server (a wrong one costs a
     second, like a wrong password). *)
  let setup ~clock t ~code ~name ~password ~confirm =
    let no_owner_yet () = if has_users t then Error "this instance already has an owner" else Ok () in
    let* () = no_owner_yet () in
    let* () = check_slowly ~clock t (fun () ->
      if ct_equal code t.setup_code then Ok ()
      else Error "wrong setup code: it is in the log printed when dwitter started") in
    create_account t ~name ~role:Role.Owner ~password ~confirm ~ready:no_owner_yet

  (* Accounts are managed downwards (Role.may_manage): [actor] must manage
     the account's role, and for a change the new role too. *)
  let manage (actor : who) role =
    if Role.may_manage actor.role role then Ok ()
    else Error (Printf.sprintf "only an owner can manage %s accounts" (Role.to_string role))

  let target t id = match Store.get_user t.store id with
    | Some u -> Ok u
    | None -> Error "no such user"

  let add_user t actor ~name ~role ~password =
    let* () = manage actor role in
    create_account t ~name ~role ~password ~confirm:password ~ready:(fun () -> Ok ())

  (* One's own password, knowing the current one; one's other sessions end. *)
  let change_password ~clock t (w : who) ~session ~current ~password ~confirm =
    match w.account with
    | None -> Error "this account's password is set by --owner-password"
    | Some id ->
      let* () = check_password ~password ~confirm in
      let stored = Store.user_password_hash t.store id in
      let* hash = check_slowly ~clock t (fun () -> match stored with
        | Some h when matches h current -> Ok (hash_password password)
        | _ -> Error "the current password is wrong") in
      Store.set_user_password t.store id hash;
      end_sessions_of t id ?except:session;
      Ok ()

  (* Someone's password set for them (forgotten); their sessions end. *)
  let reset_password t actor ~id ~password =
    let* u = target t id in
    let* () = manage actor u.user_role in
    let* () = check_password ~password ~confirm:password in
    Store.set_user_password t.store id (hash_off_loop password);
    end_sessions_of t id;
    Ok ()

  (* There must stay an owner: the built-in one, or an account. *)
  let last_owner t (u : Store.user) =
    u.user_role = Role.Owner && t.owner_password = None && Store.count_owners t.store <= 1

  let set_role t actor ~id ~role =
    let* u = target t id in
    let* () = manage actor u.user_role in
    let* () = manage actor role in
    if role <> Role.Owner && last_owner t u then Error "the last owner can't stop being one"
    else Ok (Store.set_user_role t.store id role)

  let delete_user t actor ~id =
    let* u = target t id in
    let* () = manage actor u.user_role in
    if last_owner t u then Error "the last owner can't be deleted"
    else begin
      Store.delete_user t.store id;
      end_sessions_of t id;
      Ok ()
    end

  (* An invite: a one-time link to create an account with [role] (reader or
     admin: an owner is made by promotion), valid a week.  Only the token's
     SHA-256 is stored. *)
  let token_hash token = Digestif.SHA256.(to_hex (digest_string token))

  let create_invite t actor ~role =
    let* () = manage actor role in
    if role = Role.Owner then Error "an owner is made by promotion, not invited"
    else begin
      let token = Util.random_hex 24 in
      Store.add_invite t.store ~token_hash:(token_hash token) ~role
        ~expires_at:(Unix.gettimeofday () +. invite_ttl);
      Ok token
    end

  let delete_invite t actor ~id =
    match Store.invite_role t.store id with
    | None -> Error "no such invite"
    | Some role -> let* () = manage actor role in Ok (Store.delete_invite t.store id)

  (* The invite is looked up once the password is hashed, and used up with
     the account's creation, in one go: a link works exactly once. *)
  let accept_invite t ~token ~name ~password ~confirm =
    let invite = ref None in
    let ready () = match Store.find_invite t.store ~token_hash:(token_hash token) with
      | Some found -> invite := Some found; Ok ()
      | None -> Error "this invite link is not valid, or has expired" in
    let* () = ready () in   (* before the checks: a dead link says so first *)
    let role = match !invite with Some (_, r) -> r | None -> Role.Reader in
    let* w = create_account t ~name ~role ~password ~confirm ~ready in
    Option.iter (fun (id, _) -> Store.delete_invite t.store id) !invite;
    Ok w
end

type ctx = {
  store        : Store.t;
  broker       : broker;
  filter_cache : (float * Store.filter_hits) option ref;
  status_cache : status_cache;
  ctl          : Types.pipeline_control;
  get_logs     : unit -> log_entry list;
  post_now     : unit -> bool;
  serve_mode   : bool;
  web_dir      : string option;   (* None: the copy built into the binary *)
  private_mode : bool;            (* the feed only for those signed in *)
  auth         : Auth.t;
}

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
let with_session (auth : Auth.t) flow req (w : Auth.who) =
  Http_server.write_response flow 302 ""
    ~headers:[ "Location",   (if Role.runs_instance w.role then "/admin" else "/")
             ; "Set-Cookie", Printf.sprintf "authId=%s; %s" (Auth.start_session auth w) (cookie_attrs req) ]

(* Back to a form page, with the reason it failed for it to show. *)
let redirect_error flow page msg =
  Http_server.write_redirect flow (page ^ (if String.contains page '?' then "&" else "?")
                                   ^ "error=" ^ Util.url_encode msg)

let handle_login ~env (auth : Auth.t) flow (req : Http_server.request) =
  let f = form_fields req in
  match Auth.login ~clock:(Eio.Stdenv.clock env) auth
          ~name:(String.trim (field f "name")) ~password:(field f "password") with
  | Ok w             -> with_session auth flow req w
  | Error `No_users  -> Http_server.write_redirect flow "/setup"
  | Error `Wrong     -> redirect_error flow "/login" "Wrong name or password."

let handle_setup ~env (auth : Auth.t) flow (req : Http_server.request) =
  let f = form_fields req in
  match Auth.setup ~clock:(Eio.Stdenv.clock env) auth ~code:(String.trim (field f "code"))
          ~name:(String.trim (field f "name")) ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok w    -> with_session auth flow req w
  | Error e -> redirect_error flow "/setup" e

(* POST /api/invite: an invite link's form creates the account. *)
let handle_accept_invite (auth : Auth.t) flow (req : Http_server.request) =
  let f = form_fields req in
  let token = field f "token" in
  match Auth.accept_invite auth ~token ~name:(String.trim (field f "name"))
          ~password:(field f "password") ~confirm:(field f "confirm") with
  | Ok w    -> with_session auth flow req w
  | Error e -> redirect_error flow ("/invite?token=" ^ Util.url_encode token) e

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
    (* source=LABEL, repeatable (a label is a URL for a feed: it may hold
       commas); each label stands for the sources showing it *)
    let labels = List.filter_map (fun (k, v) -> if k = "source" && v <> "" then Some v else None)
                   req.query in
    let sources = List.filter (fun n -> List.mem (Source.label n) labels)
                    (Store.doc_source_names store) in
    let items =
      if labels <> [] && sources = [] then []   (* no such source: nothing, not everything *)
      else Store.get_feed store ?cursor ~limit:(min limit max_page)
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

let find_source (c : ctx) name =
  List.find_opt (fun st -> st.src_name = name) !(c.ctl.source_status)

(* PUT /api/sources/upload?source=NAME&file=FILE_NAME, the file as the body
   (streamed to its destination, never held in memory).  The watcher picks
   the file up on its source's next listing. *)
let handle_upload (c : ctx) flow (req : Http_server.request) =
  let q k = Option.value ~default:"" (List.assoc_opt k req.query) in
  match find_source c (q "source") with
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
let handle_sources (c : ctx) flow =
  let added = List.map fst (Store.added_sources c.store) in
  let sources = List.map (function
    | `Assoc fields ->
      let name = match List.assoc_opt "name" fields with Some (`String n) -> n | _ -> "" in
      `Assoc (("removable", `Bool (List.mem name added)) :: fields)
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

(* POST /api/sources/feed, the feed's URL as the body. *)
let handle_add_feed (c : ctx) flow (req : Http_server.request) =
  let url = String.trim (req.body ()) in
  (* a fragment never reaches the server; in a spec, dwitter's own
     parameters follow '#' *)
  let url = match String.index_opt url '#' with Some i -> String.sub url 0 i | None -> url in
  if url = "" || String.exists (fun ch -> ch = ' ' || Char.code ch < 32) url then
    json_error flow 400 "paste the feed's link"
  else
    ask c flow (fun r -> Types.Add_source ("rss:" ^ url, r)) (function
      | Ok name -> Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [("name", `String name)]))
      | Error e -> json_error flow 400 e)

(* POST /api/sources/remove?source=NAME *)
let handle_remove_source (c : ctx) flow (req : Http_server.request) =
  let name = Option.value ~default:"" (List.assoc_opt "source" req.query) in
  ask c flow (fun r -> Types.Remove_source (name, r)) (function
    | Ok ()   -> Http_server.write_json flow 200 {|{"ok":true}|}
    | Error e -> json_error flow 400 e)

(* --- Accounts --- *)

(* A JSON object body's string and integer fields, as strings. *)
let json_fields (req : Http_server.request) =
  match Yojson.Basic.from_string (req.body ()) with
  | `Assoc kv -> List.filter_map (fun (k, v) -> match v with
      | `String s -> Some (k, s) | `Int n -> Some (k, string_of_int n) | _ -> None) kv
  | _ -> []
  | exception Yojson.Json_error _ -> []

let reply flow = function
  | Ok ()   -> Http_server.write_json flow 200 {|{"ok":true}|}
  | Error e -> json_error flow 400 e

let role_param f = match Role.of_string (field f "role") with
  | Some r -> Ok r
  | None -> Error "role must be owner, admin or reader"

let id_param f = match int_of_string_opt (field f "id") with
  | Some id -> Ok id
  | None -> Error "missing id"

let ( let* ) = Result.bind

(* GET /api/me *)
let handle_me flow (w : Auth.who) =
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
    ("name", `String w.name); ("role", `String (Role.to_string w.role));
    ("admin_panel", `Bool (Role.runs_instance w.role));
    (* its password is --owner-password's, not changed here *)
    ("fixed_password", `Bool (w.account = None))]))

(* POST /api/me/password {current, password, confirm} *)
let handle_change_password ~env (c : ctx) flow req (w : Auth.who) =
  let f = json_fields req in
  reply flow (Auth.change_password ~clock:(Eio.Stdenv.clock env) c.auth w
                ~session:(get_cookie req "authId")
                ~current:(field f "current") ~password:(field f "password") ~confirm:(field f "confirm"))

(* GET /api/users: accounts and pending invites, each with whether [actor]
   may manage it, and the roles [actor] may give — so the page shows only
   what it can do (the rules are Role.may_manage's). *)
let handle_users (c : ctx) flow (actor : Auth.who) =
  let may role = `Bool (Role.may_manage actor.role role) in
  let users = List.map (fun (u : Store.user) -> `Assoc [
      ("id", `Int u.user_id); ("name", `String u.user_name);
      ("role", `String (Role.to_string u.user_role)); ("created_at", `Float u.user_created);
      ("manageable", may u.user_role)])
      (Store.list_users c.store) in
  let invites = List.map (fun (i : Store.invite) -> `Assoc [
      ("id", `Int i.invite_id); ("role", `String (Role.to_string i.invite_role));
      ("created_at", `Float i.invite_created); ("expires_at", `Float i.invite_expires);
      ("manageable", may i.invite_role)])
      (Store.list_invites c.store) in
  let grantable = List.filter (Role.may_manage actor.role) Role.[Reader; Admin; Owner] in
  Http_server.write_json flow 200 (Yojson.Basic.to_string (`Assoc [
    ("users", `List users); ("invites", `List invites);
    ("grantable", `List (List.map (fun r -> `String (Role.to_string r)) grantable));
    ("owner_password_account", `Bool (c.auth.owner_password <> None))]))

(* POST /api/users/{add,role,password,delete}, /api/invites{,/delete}: JSON
   bodies; [actor] is who asks (Auth checks what they may do). *)
let handle_user_action (c : ctx) flow req (actor : Auth.who) action =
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
    (match (let* role = role_param f in Auth.create_invite auth actor ~role) with
     | Ok token ->
       Http_server.write_json flow 200 (Yojson.Basic.to_string
         (`Assoc [("link", `String ("/invite?token=" ^ token))]))
     | Error e -> json_error flow 400 e)
  | `Delete_invite -> reply flow (let* id = id_param f in Auth.delete_invite auth actor ~id)

let handle_filter_search ~store ~filter_cache flow (req : Http_server.request) =
  let q = List.assoc_opt "q" req.query |> Option.value ~default:"" in
  let hits = Store.search_filters store ~cache:filter_cache ~source_label:Source.label ~query:q in
  let strings l = `List (List.map (fun s -> `String s) l) in
  let json = `Assoc [
    ("docs",    strings hits.hit_docs);
    ("tags",    strings hits.hit_tags);
    ("sources", strings hits.hit_sources);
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

(* Who may do what:
   - the feed (its page and read APIs): anyone, or in private mode anyone
     signed in;
   - one's own profile: anyone signed in;
   - the admin panel and admin APIs: owners and admins (and bots' API
     tokens); which accounts they may change is Auth's (Role.may_manage).
   Refused: an API answers 401 (sign in) / 403 (admins only, or no owner
   yet); a page redirects to /setup, /login, or the feed. *)
let route ~env (c : ctx) flow (req : Http_server.request) =
  let who = Auth.who c.auth req in
  let has_users = Auth.has_users c.auth in
  let deny_api () = match who with
    | _ when not has_users -> json_error flow 403 "no admin yet: open /admin to set one up"
    | None   -> json_error flow 401 "sign in first"
    | Some _ -> json_error flow 403 "admins only" in
  let deny_page () = Http_server.write_redirect flow
      (if not has_users then "/setup" else if who = None then "/login" else "/") in
  (* Who may: the guards below run [f] (given the account, for the ones
     that need it) or refuse. *)
  let admin    = match who with Some w when Role.runs_instance w.role -> Some w | _ -> None in
  let reader   = not c.private_mode || who <> None in
  let admin_api      f = match admin with Some w -> f w | None -> deny_api () in
  let signed_in_api  f = match who   with Some w -> f w | None -> deny_api () in
  let guard_api      f = admin_api (fun _ -> f ()) in
  let guard_page     f = if admin <> None then f () else deny_page () in
  let signed_in_page f = if who <> None then f () else deny_page () in
  let reader_api     f = if reader then f () else deny_api () in
  let reader_page    f = if reader then f () else deny_page () in
  let page file = handle_static ~env ~web_dir:c.web_dir flow file in
  match req.meth, req.path with
  (* The feed: public, or for those signed in (private mode) *)
  | "GET",  ("/" | "/index.html") -> reader_page (fun () -> page "/index.html")
  | "GET",  "/api/feed"          -> reader_api (fun () -> handle_feed          ~store:c.store flow req)
  | "GET",  "/api/stream"        -> reader_api (fun () -> handle_sse           ~store:c.store c.broker flow req)
  | "GET",  "/api/random"        -> reader_api (fun () -> handle_random        ~store:c.store flow)
  | "GET",  "/api/item"          -> reader_api (fun () -> handle_item          ~store:c.store flow req)
  | "GET",  "/api/filter-search" -> reader_api (fun () -> handle_filter_search ~store:c.store ~filter_cache:c.filter_cache flow req)
  (* Signing in *)
  | "GET",  "/login" when not has_users -> Http_server.write_redirect flow "/setup"
  | "GET",  "/login"            -> page "/login.html"
  | "GET",  "/setup" when has_users -> Http_server.write_redirect flow "/login"
  | "GET",  "/setup"            -> page "/setup.html"
  | "GET",  "/invite"           -> page "/invite.html"
  | "POST", "/api/login"        -> handle_login        ~env c.auth flow req
  | "POST", "/api/setup"        -> handle_setup        ~env c.auth flow req
  | "POST", "/api/invite"       -> handle_accept_invite c.auth flow req
  | "POST", "/api/logout"       -> handle_logout       c.auth flow req
  (* One's own account *)
  | "GET",  "/profile"          -> signed_in_page (fun () -> page "/profile.html")
  | "GET",  "/api/me"           -> signed_in_api (handle_me flow)
  | "POST", "/api/me/password"  -> signed_in_api (handle_change_password ~env c flow req)
  (* Users (admins) *)
  | "GET",  "/api/users"        -> admin_api (handle_users c flow)
  | "POST", "/api/users/add"    -> admin_api (fun w -> handle_user_action c flow req w `Add)
  | "POST", "/api/users/role"   -> admin_api (fun w -> handle_user_action c flow req w `Role)
  | "POST", "/api/users/password" -> admin_api (fun w -> handle_user_action c flow req w `Password)
  | "POST", "/api/users/delete" -> admin_api (fun w -> handle_user_action c flow req w `Delete)
  | "POST", "/api/invites"      -> admin_api (fun w -> handle_user_action c flow req w `Invite)
  | "POST", "/api/invites/delete" -> admin_api (fun w -> handle_user_action c flow req w `Delete_invite)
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
  | "POST", "/api/sources/feed"  -> guard_api (fun () -> handle_add_feed c flow req)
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
  if not (Auth.has_users c.auth) then
    Printf.printf "No admin yet: open http://localhost:%d/admin and enter setup code %s\n%!"
      cfg.port c.auth.setup_code;
  if c.private_mode then Printf.printf "Private: the feed is only for those signed in\n%!";
  Printf.printf "Listening on http://localhost:%d\n%!" cfg.port;
  Http_server.run ~env ~sw ~port:cfg.port (make_handler ~env c)
