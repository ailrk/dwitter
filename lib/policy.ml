(* Who may do what: the rules about rights, apart from the data (Store,
   Workspace) and from identity (Auth). *)

open Types

(* [w]'s own access to [workspace], by its reach. *)
let own_access store (w : who) workspace =
  match w.reach with
  | Everywhere -> Some Access.Manager
  | Memberships user -> Store.membership store ~workspace ~user
  | Only (ws, a) when ws = workspace -> Some a
  | Only _ -> None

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

let is_owner (w : who) = w.role = Role.Owner

(* A signed-in account, not a bot's token. *)
let is_account (w : who) = w.account <> None || is_owner w

(* [w] holds [p]: the owner holds every permission; a bot none. *)
let holds (w : who) p = is_owner w || (is_account w && List.mem p w.permissions)

(* [w] has at least [level] in some workspace *)
let reaches store w level =
  workspaces_of store (Some w)
  |> List.exists (fun (_, a) -> Access.at_least a level)

let may_use_panel store w =
  is_owner w || (is_account w && w.permissions <> []) || reaches store w Access.Editor

type action =
  | Manage_users
  | Reset_password
  | Invite of (workspace_id * Access.t) option
  | Create_workspace
  | Save_mode
  | Run_workspace of workspace_id
  | Hold_workspace
  | Run_instance
  | Open_document of workspace_id

(* Running a workspace takes the owner or a signed-in manager of it, never a
   bot. *)
let runs store w workspace =
  is_owner w || (is_account w && own_access store w workspace = Some Access.Manager)

let check store (w : who) action =
  let only cond msg = if cond then Ok () else Error msg in
  match action with
  | Manage_users ->
      only (holds w Permission.Manage_users) "only the owner, or someone allowed to manage users, can do that"
  | Reset_password ->
      (* whoever sets a password can sign in as its account *)
      only (is_owner w) "only the owner sets another account's password"
  | Invite None ->
      only (holds w Permission.Manage_users) "only the owner, or someone allowed to manage users, can invite"
  | Invite (Some (workspace, _)) ->
      (* not Manage_users: it could invite itself in *)
      only (runs store w workspace) "only the owner or a manager of this workspace can invite someone into it"
  | Create_workspace ->
      only (holds w Permission.Create_workspaces) "only the owner, or someone allowed to create workspaces, can do that"
  | Save_mode ->
      (* a lab's draft kept: whoever runs a lab, or makes workspaces to use modes in *)
      only (holds w Permission.Create_workspaces || (is_account w && reaches store w Access.Manager))
        "only a workspace's manager, or someone allowed to create workspaces, saves modes"
  | Run_workspace workspace ->
      only (runs store w workspace) "only the owner or a manager of this workspace can do that"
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
