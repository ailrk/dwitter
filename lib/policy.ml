(* Who may do what: the rules about rights, apart from the data (Store,
   Workspace) and from identity (Auth). *)

open Types

(* [w]'s own access to [workspace], by its reach.  An account manager has
   none, even from memberships it had before being made one. *)
let own_access store (w : who) workspace =
  match w.reach with
  | Everywhere -> Some Access.Manager
  | Memberships user -> Store.membership store ~workspace ~user
  | Only (ws, a) when ws = workspace -> Some a
  | Only _ -> None
  | Nowhere -> None

(* What the workspace's visibility lets [who] do without access of its own:
   read it, if it is public, or internal and [who] is a signed-in user. *)
let visible_access store (who : who option) workspace =
  let signed_in_user =
    match who with
    | Some { reach = Memberships _; _ } -> true
    | _ -> false
  in
  match Store.get_workspace store workspace with
  | Some { ws_visibility = Visibility.Public; _ } -> Some Access.Reader
  | Some { ws_visibility = Visibility.Internal; _ } when signed_in_user -> Some Access.Reader
  | _ -> None

let access store (who : who option) workspace =
  let own =
    match who with
    | Some w -> own_access store w workspace
    | None -> None
  in
  match own with
  | Some a -> Some a
  | None -> visible_access store who workspace

let workspaces_of store who =
  let with_access (id, _name) =
    access store who id
    |> Option.map (fun a -> (id, a))
  in
  Store.workspaces store
  |> List.filter_map with_access

let home (who : who option) =
  match who with
  | Some { reach = Only (workspace, _); _ } -> workspace
  | _ -> default_workspace

(* [w] has at least [level] in some workspace *)
let reaches store w level =
  workspaces_of store (Some w)
  |> List.exists (fun (_, a) -> Access.at_least a level)

let may_use_panel store w =
  Role.manages_accounts w.role || reaches store w Access.Editor

type action =
  | Manage_accounts of Role.t
  | Invite of Role.t * (workspace_id * Access.t) option
  | Create_workspace
  | Run_workspace of workspace_id
  | Hold_workspace
  | Run_instance
  | Open_document of workspace_id

let is_owner (w : who) = w.role = Role.Owner

(* A signed-in account, not a bot's token. *)
let is_account (w : who) = w.account <> None

(* Running a workspace takes the owner or a signed-in manager of it: never
   a bot, nor an account manager, which could otherwise let itself in. *)
let runs store w workspace =
  let manages = own_access store w workspace = Some Access.Manager in
  is_owner w || (is_account w && manages)

let rec check store (w : who) action =
  let only cond msg = if cond then Ok () else Error msg in
  match action with
  | Manage_accounts role ->
      let msg = Printf.sprintf "only an owner can manage %s accounts" (Role.to_string role) in
      only (Role.may_manage w.role role) msg
  | Invite (role, None) ->
      check store w (Manage_accounts role)
  | Invite (Role.User, Some (workspace, _)) ->
      only (runs store w workspace)
        "only the owner or a manager of this workspace can invite someone into it"
  | Invite (_, Some _) ->
      Error "an invite into a workspace is for a user"
  | Create_workspace ->
      let runs_one = is_account w && reaches store w Access.Manager in
      only (is_owner w || runs_one)
        "only the owner or a workspace's manager can create a workspace"
  | Run_workspace workspace ->
      only (runs store w workspace)
        "only the owner or a manager of this workspace can do that"
  | Hold_workspace ->
      only (is_owner w) "only the owner can place or lift a legal hold"
  | Run_instance ->
      only (is_owner w) "only the owner runs the instance"
  | Open_document workspace ->
      (* a feed may be public; the documents it is made from aren't *)
      only (own_access store w workspace <> None) "only the workspace's members open its documents"

let allows store w action = Result.is_ok (check store w action)

let creator_member (w : who) =
  match w.reach with
  | Memberships user -> Some user
  | _ -> None
