(* Accounts.  A request is from a signed-in account (a session token, which
   the server keeps in a cookie) or a bot (an API token).  What it may do
   follows its role across the instance (Types.Role) and its access to each
   workspace (Types.Access): an owner's is everywhere; a user's comes from
   its memberships; a bot's token is for one workspace; an account manager
   has none.  A workspace's visibility lets others read it too.  Nothing here knows HTTP: the server hands in the tokens
   and turns the results into responses.

   Accounts are kept, hashed, in the database; --owner-password adds an
   owner stored nowhere.  Until there is an owner, /admin asks for one
   together with a setup code printed in the server's log, so only someone
   who can read the log can claim the instance.  Sign-ins and password
   checks are serialised and each failure costs a second, capping guessing
   at ~1/s.  Sessions expire after [ttl] and end on sign-out. *)

open Types
open Util

(* Equal strings, in time independent of where they differ (tokens, codes,
   password hashes). *)
let ct_equal a b =
  let n = String.length a in
  if String.length b <> n then false
  else
    let r = ref 0 in
    String.iteri (fun i c -> r := !r lor (Char.code c lxor Char.code b.[i])) a;
    !r = 0

(* Where an account's own access reaches. *)
type reach =
  | Everywhere                        (* an owner: manages every workspace *)
  | Memberships of int                (* a user: its account's memberships *)
  | Only of (workspace_id * Access.t) (* a bot: its token's workspace *)
  | Nowhere                           (* an account manager *)

(* Who a request is from.  [account]: the stored account; None for the
   built-in owner of --owner-password and for bots' API tokens, which are
   stored nowhere. *)
type who = { account : int option; name : string; role : Role.t; reach : reach }

type t = {
  store          : Store.t;
  owner_password : string option;   (* --owner-password, hashed *)
  dummy_hash     : string;          (* checked for unknown names: same cost *)
  setup_code     : string;
  api_tokens     : (string * (workspace_id * Access.t)) list;   (* token -> its workspace *)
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

let reach_of id = function
  | Role.Owner -> Everywhere
  | Role.User -> Memberships id
  | Role.Account_manager -> Nowhere

let builtin_owner = { account = None; name = "owner"; role = Role.Owner; reach = Everywhere }
(* A bot is named by its token's hash, so the audit log tells bots apart
   without keeping the token. *)
let bot token scope =
  { account = None; name = "bot " ^ String.sub Digestif.SHA256.(to_hex (digest_string token)) 0 8;
    role = Role.User; reach = Only scope }

let create ~store ~password ~api_tokens =
  { store; api_tokens;
    owner_password = (if password <> "" then Some (hash_password password) else None);
    dummy_hash = hash_password (Util.random_hex 8);
    setup_code = Util.random_hex 6;
    sessions = Hashtbl.create 8; lock = Eio.Mutex.create () }

let has_users t = t.owner_password <> None || Store.count_users t.store > 0
let setup_code t = t.setup_code
let has_builtin_owner t = t.owner_password <> None
let who_of (u : Store.user) =
  { account = Some u.user_id; name = u.user_name; role = u.user_role; reach = reach_of u.user_id u.user_role }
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
let who t ~session ~bearer =
  let from_session = match session with
    | None -> None
    | Some token ->
      match Hashtbl.find_opt t.sessions token with
      | Some (Some id, exp) when exp > Unix.gettimeofday () -> Option.map who_of (Store.get_user t.store id)
      | Some (None, exp) when exp > Unix.gettimeofday () && t.owner_password <> None -> Some builtin_owner
      | _ -> None in
  match from_session, bearer with
  | Some w, _ -> Some w
  | None, Some token ->
    List.find_map (fun (t', scope) -> if ct_equal token t' then Some (bot token scope) else None) t.api_tokens
  | None, None -> None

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
  | Some id -> Ok { account = Some id; name; role; reach = reach_of id role }
  | None -> Error "that name is taken"

(* --- Access to workspaces --- *)

(* [w]'s own access to [workspace], by its reach.  An account manager has
   none, even from memberships it had before being made one. *)
let own_access t (w : who) workspace = match w.reach with
  | Everywhere -> Some Access.Manager
  | Memberships user -> Store.membership t.store ~workspace ~user
  | Only (ws, a) -> if ws = workspace then Some a else None
  | Nowhere -> None

(* What a request from [who] (None: not signed in) may do in [workspace]:
   its own access, else what the visibility gives — reading, to anyone if
   public, to any signed-in user if internal. *)
let access t (who : who option) workspace =
  match Option.bind who (fun w -> own_access t w workspace) with
  | Some a -> Some a
  | None ->
    match Store.get_workspace t.store workspace, who with
    | Some { ws_visibility = Visibility.Public; _ }, _
    | Some { ws_visibility = Visibility.Internal; _ }, Some { reach = Memberships _; _ } -> Some Access.Reader
    | _ -> None

let manages t w workspace = own_access t w workspace = Some Access.Manager

(* The workspaces (not deleted) a request from [who] may see, with its
   access to each. *)
let workspaces_of t who =
  List.filter_map (fun (id, _) -> Option.map (fun a -> (id, a)) (access t who id)) (Store.workspaces t.store)

let runs_some t w = List.exists (fun (_, a) -> a = Access.Manager) (workspaces_of t (Some w))

(* The admin panel: whoever manages accounts, or adds to a workspace
   (an editor's uploads, a manager's sources and pipeline). *)
let may_use_admin t w =
  Role.manages_accounts w.role
  || List.exists (fun (_, a) -> Access.at_least a Access.Editor) (workspaces_of t (Some w))

(* A workspace's members are changed by the owner or its managers — never
   an account manager, which could otherwise let itself in, nor a bot. *)
let may_grant t (w : who) workspace =
  w.role = Role.Owner || (w.account <> None && manages t w workspace)

let workspace_exists t workspace = match Store.get_workspace t.store workspace with
  | Some { ws_deleted_at = None; _ } -> Ok ()
  | _ -> Error "no such workspace"

let set_member t actor ~workspace ~user access =
  if not (may_grant t actor workspace) then
    Error "only the owner or a manager of this workspace can change its members"
  else
    let* () = workspace_exists t workspace in
    match Store.get_user t.store user with
    | None -> Error "no such user"
    | Some u when u.user_role <> Role.User -> Error "only users are members: an owner sees every workspace, an account manager none"
    | Some _ -> Ok (Store.set_membership t.store ~workspace ~user access)

let remove_member t actor ~workspace ~user =
  if not (may_grant t actor workspace) then
    Error "only the owner or a manager of this workspace can change its members"
  else Ok (Store.remove_membership t.store ~workspace ~user)

(* Workspaces themselves: created by the owner or anyone running one (the
   creator then runs the new one); deleted or restored by those who may
   grant its membership; held (legal hold) by the owner only. *)
let may_create_workspace t w =
  w.role = Role.Owner || (w.account <> None && runs_some t w)

let created_by t (w : who) workspace =
  match w.reach with
  | Memberships user -> Store.set_membership t.store ~workspace ~user Access.Manager
  | _ -> ()

let set_visibility t actor workspace v =
  if not (may_grant t actor workspace) then
    Error "only the owner or a manager of this workspace can change who reads it"
  else
    let* () = workspace_exists t workspace in
    Ok (Store.set_visibility t.store workspace v)

let may_hold (w : who) = w.role = Role.Owner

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

(* An invite: a one-time link to create an account with [role] (a user or an
   account manager: an owner is made by promotion), valid a week, and with
   [membership] a membership of that workspace too.  Who may make one: whoever
   manages the role's accounts — or, for a user joining a workspace, the
   owner or that workspace's managers.  Only the token's SHA-256 is stored. *)
let token_hash token = Digestif.SHA256.(to_hex (digest_string token))

let may_invite t actor ~role ~membership =
  match membership with
  | Some (workspace, _) when role = Role.User ->
    if may_grant t actor workspace then workspace_exists t workspace
    else Error "only the owner or a manager of this workspace can invite someone into it"
  | Some _ -> Error "an invite into a workspace is for a user"
  | None -> manage actor role

let create_invite t actor ~role ?membership () =
  let* () = may_invite t actor ~role ~membership in
  if role = Role.Owner then Error "an owner is made by promotion, not invited"
  else begin
    let token = Util.random_hex 24 in
    Store.add_invite t.store ~token_hash:(token_hash token) ~role ?membership
      ~expires_at:(Unix.gettimeofday () +. invite_ttl) ();
    Ok token
  end

let delete_invite t actor ~id =
  match Store.get_invite t.store id with
  | None -> Error "no such invite"
  | Some i ->
    let* () = may_invite t actor ~role:i.invite_role ~membership:i.invite_membership in
    Ok (Store.delete_invite t.store id)

(* The invite is looked up once the password is hashed, and used up with
   the account's creation, in one go: a link works exactly once. *)
let accept_invite t ~token ~name ~password ~confirm =
  let invite = ref None in
  let ready () = match Store.find_invite t.store ~token_hash:(token_hash token) with
    | Some found -> invite := Some found; Ok ()
    | None -> Error "this invite link is not valid, or has expired" in
  let* () = ready () in   (* before the checks: a dead link says so first *)
  let role = match !invite with Some i -> i.Store.invite_role | None -> Role.User in
  let* w = create_account t ~name ~role ~password ~confirm ~ready in
  Option.iter (fun (i : Store.invite) ->
    Option.iter (fun (workspace, access) ->
      Option.iter (fun user -> Store.set_membership t.store ~workspace ~user access) w.account)
      i.invite_membership;
    Store.delete_invite t.store i.invite_id) !invite;
  Ok w
