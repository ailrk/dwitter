(* A workspace's lifecycle: the rules, kept apart from the storage (Store)
   and from what deleting sets in motion (the pipeline stops its sources,
   the sweep purges it).

   live --delete--> deleted --(undo window)--> purged
          <--restore--
   Default is never deleted.  A legal hold blocks deleting, and purging a
   workspace already deleted.  Errors are messages for the person. *)

open Types

(* How long a deleted workspace can be restored before it is purged. *)
let undo_window = 7. *. 86400.

let ( let* ) = Result.bind

let find store id =
  match Store.get_workspace store id with
  | Some w -> Ok w
  | None -> Error "no such workspace"

(* A name: 1 to 64 characters, no control characters, unique in any case. *)
let create store ~name =
  let name = String.trim name in
  let has_control_char = String.exists (fun c -> Char.code c < 32) name in
  if name = "" || String.length name > 64 then
    Error "a name is 1 to 64 characters"
  else if has_control_char then
    Error "a name can't contain control characters"
  else
    match Store.add_workspace store ~name with
    | Some id -> Ok id
    | None -> Error "that name is taken"

let delete store id =
  let* w = find store id in
  if id = default_workspace then
    Error "Default can't be deleted"
  else if w.ws_legal_hold then
    Error "it is under a legal hold"
  else if w.ws_deleted_at <> None then
    Error "it is already deleted"
  else
    Ok (Store.set_workspace_deleted store id (Some (Unix.gettimeofday ())))

let restore store id =
  let* w = find store id in
  if w.ws_deleted_at = None then
    Error "it isn't deleted"
  else
    Ok (Store.set_workspace_deleted store id None)

let set_legal_hold store id on =
  let* _ = find store id in
  Ok (Store.set_legal_hold store id on)

(* Not deleted: what members, settings and invites are about. *)
let live store id =
  let* w = find store id in
  if w.ws_deleted_at <> None then Error "it is deleted" else Ok w

(* [change ()] if the workspace is live *)
let if_live store id change =
  let* _ = live store id in
  Ok (change ())

let set_visibility store id v =
  if_live store id (fun () -> Store.set_visibility store id v)

(* Members are users: an owner reaches every workspace already, an account
   manager none. *)
let set_member store id ~user access =
  let* _ = live store id in
  match Store.get_user store user with
  | None ->
      Error "no such user"
  | Some u when u.user_role <> Role.User ->
      Error "only users are members: an owner sees every workspace, an account manager none"
  | Some _ ->
      Ok (Store.set_membership store ~workspace:id ~user access)

let remove_member store id ~user =
  Ok (Store.remove_membership store ~workspace:id ~user)

(* Its pipeline: whether its tasks wait, and which of its docs goes next. *)
let set_paused store id on =
  if_live store id (fun () -> Store.set_paused store id on)

let set_strategy store id strategy =
  if_live store id (fun () -> Store.set_strategy store id strategy)

(* How its posts reach its feed. *)
let set_delivery store id delivery =
  if_live store id (fun () -> Store.set_delivery store id delivery)

(* Its share of the pipeline's turns against other workspaces'. *)
let set_weight store id n =
  if n < 1 || n > 100 then
    Error "a weight is 1 to 100"
  else
    if_live store id (fun () -> Store.set_weight store id n)

(* Deleted workspaces whose undo window has passed, and that aren't held. *)
let due_for_purge store =
  let before = Unix.gettimeofday () -. undo_window in
  Store.workspaces_to_purge store ~before
