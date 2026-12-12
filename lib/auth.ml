(* Who a request is from, and the accounts: a signed-in account (a session
   token, which the server keeps in a cookie) or a bot (an API token, for
   one workspace).  What a caller may do is Policy's; changes to accounts
   and invites are checked with it here.  Nothing here knows HTTP: the
   server hands in the tokens and turns the results into responses.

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
  else begin
    let diff = ref 0 in
    String.iteri (fun i c -> diff := !diff lor (Char.code c lxor Char.code b.[i])) a;
    !diff = 0
  end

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

let ( let* ) = Result.bind

(* --- Passwords --- *)

(* "pbkdf2-sha256$<iterations>$<salt>$<hash>" *)
let hash_password password =
  let salt = Util.random_hex 16 in
  let hash = Util.pbkdf2_sha256 ~password ~salt ~iterations in
  Printf.sprintf "pbkdf2-sha256$%d$%s$%s" iterations salt hash

let matches stored password =
  match String.split_on_char '$' stored with
  | [ "pbkdf2-sha256"; n; salt; hash ] ->
      (match int_of_string_opt n with
       | Some iterations -> ct_equal hash (Util.pbkdf2_sha256 ~password ~salt ~iterations)
       | None -> false)
  | _ -> false

(* Hashing runs in a system thread, so other requests are served meanwhile.
   A check of a password someone types runs under the lock, and a wrong one
   costs a second: guessing is slow.  A new password is hashed first, and
   only then is the account checked and written, with no wait in between —
   so two requests can't both pass the check (two owners, an invite used
   twice). *)
let check_slowly ~clock t attempt =
  let attempt_once () =
    let result = Eio_unix.run_in_systhread attempt in
    if Result.is_error result then Eio.Time.sleep clock 1.0;
    result
  in
  with_mutex t.lock attempt_once

let hash_off_loop password =
  Eio_unix.run_in_systhread (fun () -> hash_password password)

let check_password ~password ~confirm =
  if String.length password < min_length then
    Error (Printf.sprintf "a password needs at least %d characters" min_length)
  else if password <> confirm then
    Error "the two passwords differ"
  else
    Ok ()

(* --- Who --- *)

let reach_of id = function
  | Role.Owner -> Everywhere
  | Role.User -> Memberships id
  | Role.Account_manager -> Nowhere

let builtin_owner =
  { account = None
  ; name    = "owner"
  ; role    = Role.Owner
  ; reach   = Everywhere
  }

(* A bot is named by its token's hash, so the audit log tells bots apart
   without keeping the token. *)
let bot token scope =
  let token_id = String.sub Digestif.SHA256.(to_hex (digest_string token)) 0 8 in
  { account = None
  ; name    = "bot " ^ token_id
  ; role    = Role.User
  ; reach   = Only scope
  }

let who_of (u : Store.user) =
  { account = Some u.user_id
  ; name    = u.user_name
  ; role    = u.user_role
  ; reach   = reach_of u.user_id u.user_role
  }

let create ~store ~password ~api_tokens =
  { store
  ; api_tokens
  ; owner_password = (if password <> "" then Some (hash_password password) else None)
  ; dummy_hash     = hash_password (Util.random_hex 8)
  ; setup_code     = Util.random_hex 6
  ; sessions       = Hashtbl.create 8
  ; lock           = Eio.Mutex.create ()
  }

let has_users t = t.owner_password <> None || Store.count_users t.store > 0
let setup_code t = t.setup_code
let has_builtin_owner t = t.owner_password <> None

let is_builtin_owner t name =
  t.owner_password <> None && String.lowercase_ascii name = builtin_owner.name

(* --- Sessions --- *)

let start_session t (w : who) =
  let now = Unix.gettimeofday () in
  let unexpired _token ((_, expiry) as session) = if expiry > now then Some session else None in
  Hashtbl.filter_map_inplace unexpired t.sessions;
  let token = Util.random_hex 32 in
  Hashtbl.replace t.sessions token (w.account, now +. ttl);
  token

let end_session t token = Hashtbl.remove t.sessions token

(* An account's sessions, but [except] (theirs, when they changed their
   own password): signed out everywhere else. *)
let end_sessions_of ?except t id =
  let others token ((account, _) as session) =
    if account = Some id && Some token <> except then None else Some session
  in
  Hashtbl.filter_map_inplace others t.sessions

(* The account a request comes from, looked up anew each time: a role
   changed or an account deleted takes effect at once. *)
let who t ~session ~bearer =
  let now = Unix.gettimeofday () in
  let from_session token =
    match Hashtbl.find_opt t.sessions token with
    | Some (Some id, expiry) when expiry > now ->
        Store.get_user t.store id
        |> Option.map who_of
    | Some (None, expiry) when expiry > now && t.owner_password <> None ->
        Some builtin_owner
    | _ ->
        None
  in
  let from_bearer token =
    t.api_tokens
    |> List.find_map (fun (known, scope) ->
           if ct_equal token known then Some (bot token scope) else None)
  in
  match Option.bind session from_session with
  | Some w -> Some w
  | None -> Option.bind bearer from_bearer

(* --- Accounts --- *)

let check_name t name =
  let is_allowed_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-' -> true
    | _ -> false
  in
  let valid_length =
    let len = String.length name in
    len >= 1 && len <= 32
  in
  if not valid_length || not (String.for_all is_allowed_char name) then
    Error "a name is 1 to 32 letters, digits, '.', '_' or '-'"
  else if is_builtin_owner t name then
    Error "the name owner is the --owner-password account"
  else
    Ok ()

(* A new account: name and password checked, the password hashed, then
   [ready] (checked again after the hashing) and the write, together. *)
let create_account t ~name ~role ~password ~confirm ~ready =
  let* () = check_name t name in
  let* () = check_password ~password ~confirm in
  let password_hash = hash_off_loop password in
  let* () = ready () in
  match Store.add_user t.store ~name ~role ~password_hash with
  | Some id -> Ok { account = Some id; name; role; reach = reach_of id role }
  | None -> Error "that name is taken"

let login ~clock t ~name ~password =
  let account =
    if is_builtin_owner t name then
      t.owner_password
      |> Option.map (fun hash -> (builtin_owner, hash))
    else
      Store.user_login t.store name
      |> Option.map (fun (u, hash) -> (who_of u, hash))
  in
  let attempt () =
    match account with
    | Some (w, hash) when matches hash password -> Ok w
    | Some _ -> Error `Wrong
    | None ->
        (* the same cost as a known name's *)
        ignore (matches t.dummy_hash password);
        Error `Wrong
  in
  if not (has_users t) then Error `No_users
  else check_slowly ~clock t attempt

(* The owner, chosen on the first visit; the setup code printed at
   startup proves it is whoever runs the server (a wrong one costs a
   second, like a wrong password). *)
let setup ~clock t ~code ~name ~password ~confirm =
  let no_owner_yet () =
    if has_users t then Error "this instance already has an owner" else Ok ()
  in
  let right_code () =
    if ct_equal code t.setup_code then Ok ()
    else Error "wrong setup code: it is in the log printed when dwitter started"
  in
  let* () = no_owner_yet () in
  let* () = check_slowly ~clock t right_code in
  create_account t ~name ~role:Role.Owner ~password ~confirm ~ready:no_owner_yet

(* Accounts are managed downwards (Policy): [actor] must manage the
   account's role, and for a change the new role too. *)
let manage t (actor : who) role =
  Policy.check t.store actor (Policy.Manage_accounts role)

let target t id =
  match Store.get_user t.store id with
  | Some u -> Ok u
  | None -> Error "no such user"

let add_user t actor ~name ~role ~password =
  let* () = manage t actor role in
  create_account t ~name ~role ~password ~confirm:password ~ready:(fun () -> Ok ())

(* One's own password, knowing the current one; one's other sessions end. *)
let change_password ~clock t (w : who) ~session ~current ~password ~confirm =
  match w.account with
  | None ->
      Error "this account's password is set by --owner-password"
  | Some id ->
      let stored = Store.user_password_hash t.store id in
      let rehash () =
        match stored with
        | Some hash when matches hash current -> Ok (hash_password password)
        | _ -> Error "the current password is wrong"
      in
      let* () = check_password ~password ~confirm in
      let* hash = check_slowly ~clock t rehash in
      Store.set_user_password t.store id hash;
      end_sessions_of t id ?except:session;
      Ok ()

(* Someone's password set for them (forgotten); their sessions end. *)
let reset_password t actor ~id ~password =
  let* u = target t id in
  let* () = manage t actor u.user_role in
  let* () = check_password ~password ~confirm:password in
  Store.set_user_password t.store id (hash_off_loop password);
  end_sessions_of t id;
  Ok ()

(* There must stay an owner: the built-in one, or an account. *)
let last_owner t (u : Store.user) =
  u.user_role = Role.Owner
  && t.owner_password = None
  && Store.count_owners t.store <= 1

let set_role t actor ~id ~role =
  let* u = target t id in
  let* () = manage t actor u.user_role in
  let* () = manage t actor role in
  if role <> Role.Owner && last_owner t u then
    Error "the last owner can't stop being one"
  else
    Ok (Store.set_user_role t.store id role)

let delete_user t actor ~id =
  let* u = target t id in
  let* () = manage t actor u.user_role in
  if last_owner t u then
    Error "the last owner can't be deleted"
  else begin
    Store.delete_user t.store id;
    end_sessions_of t id;
    Ok ()
  end

(* --- Invites ---

   A one-time link to create an account with [role] (a user or an account
   manager: an owner is made by promotion), valid a week, and with
   [membership] a membership of that (live) workspace too.  Who may make or
   revoke one is Policy's.  Only the token's SHA-256 is stored. *)

let token_hash token = Digestif.SHA256.(to_hex (digest_string token))

let create_invite t actor ~role ?membership () =
  let workspace_live () =
    match membership with
    | Some (workspace, _) -> Result.map ignore (Workspace.live t.store workspace)
    | None -> Ok ()
  in
  let* () = Policy.check t.store actor (Policy.Invite (role, membership)) in
  let* () = workspace_live () in
  if role = Role.Owner then
    Error "an owner is made by promotion, not invited"
  else begin
    let token = Util.random_hex 24 in
    let expires_at = Unix.gettimeofday () +. invite_ttl in
    Store.add_invite t.store ~token_hash:(token_hash token) ~role ?membership ~expires_at ();
    Ok token
  end

let delete_invite t actor ~id =
  match Store.get_invite t.store id with
  | None ->
      Error "no such invite"
  | Some invite ->
      let action = Policy.Invite (invite.invite_role, invite.invite_membership) in
      let* () = Policy.check t.store actor action in
      Ok (Store.delete_invite t.store id)

(* The invite is looked up once the password is hashed, and used up with
   the account's creation, in one go: a link works exactly once. *)
let accept_invite t ~token ~name ~password ~confirm =
  let invite = ref None in
  let ready () =
    match Store.find_invite t.store ~token_hash:(token_hash token) with
    | Some found ->
        invite := Some found;
        Ok ()
    | None ->
        Error "this invite link is not valid, or has expired"
  in
  let use_up (w : who) (i : Store.invite) =
    (match i.invite_membership, w.account with
     | Some (workspace, access), Some user -> Store.set_membership t.store ~workspace ~user access
     | _ -> ());
    Store.delete_invite t.store i.invite_id
  in
  (* before the other checks: a dead link says so first *)
  let* () = ready () in
  let role =
    match !invite with
    | Some i -> i.invite_role
    | None -> Role.User
  in
  let* w = create_account t ~name ~role ~password ~confirm ~ready in
  Option.iter (use_up w) !invite;
  Ok w
