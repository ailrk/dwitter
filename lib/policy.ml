(* Who may do what: the rules about rights, apart from the data (Store,
   Workspace) and from identity (Auth). *)

open Types

(* [w]'s own access to [workspace], by its reach.  An account manager has
   none, even from memberships it had before being made one. *)
let own_access store (w : who) workspace = match w.reach with
  | Everywhere -> Some Access.Manager
  | Memberships user -> Store.membership store ~workspace ~user
  | Only (ws, a) -> if ws = workspace then Some a else None
  | Nowhere -> None

let access store (who : who option) workspace =
  match Option.bind who (fun w -> own_access store w workspace) with
  | Some a -> Some a
  | None ->
    match Store.get_workspace store workspace, who with
    | Some { ws_visibility = Visibility.Public; _ }, _
    | Some { ws_visibility = Visibility.Internal; _ }, Some { reach = Memberships _; _ } -> Some Access.Reader
    | _ -> None

let workspaces_of store who =
  List.filter_map (fun (id, _) -> Option.map (fun a -> (id, a)) (access store who id)) (Store.workspaces store)

let home (who : who option) = match who with
  | Some { reach = Only (workspace, _); _ } -> workspace
  | _ -> default_workspace

(* [w] has at least [level] in some workspace *)
let reaches store w level =
  List.exists (fun (_, a) -> Access.at_least a level) (workspaces_of store (Some w))

let may_use_panel store w = Role.manages_accounts w.role || reaches store w Access.Editor

type action =
  | Manage_accounts of Role.t
  | Invite of Role.t * (workspace_id * Access.t) option
  | Create_workspace
  | Run_workspace of workspace_id
  | Hold_workspace
  | Run_instance

(* Running a workspace takes the owner or a signed-in manager of it: never
   a bot, nor an account manager, which could otherwise let itself in. *)
let runs store w workspace =
  w.role = Role.Owner || (w.account <> None && own_access store w workspace = Some Access.Manager)

let rec check store (w : who) action =
  let only cond msg = if cond then Ok () else Error msg in
  match action with
  | Manage_accounts role ->
    only (Role.may_manage w.role role)
      (Printf.sprintf "only an owner can manage %s accounts" (Role.to_string role))
  | Invite (role, None) -> check store w (Manage_accounts role)
  | Invite (Role.User, Some (workspace, _)) ->
    only (runs store w workspace) "only the owner or a manager of this workspace can invite someone into it"
  | Invite (_, Some _) -> Error "an invite into a workspace is for a user"
  | Create_workspace ->
    only (w.role = Role.Owner || (w.account <> None && reaches store w Access.Manager))
      "only the owner or a workspace's manager can create a workspace"
  | Run_workspace workspace ->
    only (runs store w workspace) "only the owner or a manager of this workspace can do that"
  | Hold_workspace -> only (w.role = Role.Owner) "only the owner can place or lift a legal hold"
  | Run_instance -> only (w.role = Role.Owner) "only the owner runs the instance"

let allows store w action = Result.is_ok (check store w action)

let creator_member (w : who) = match w.reach with
  | Memberships user -> Some user
  | _ -> None
