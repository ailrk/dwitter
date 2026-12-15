type keep =
  | Logged
  | Self_logged
  | Routine

type t =
  { action : string
  ; label  : string
  ; keep   : keep
  }

let make keep action label = { action; label; keep }
let logged = make Logged
let routine = make Routine
let self_logged = make Self_logged

let sign_in       = self_logged "sign in" "Signed in"
let set_up        = self_logged "set up the instance" "Set up the instance"
let accept_invite = self_logged "accept an invite" "Accepted an invite"
let export_audit  = self_logged "export the audit log" "Exported the audit log"

(* Every change a request can make. *)
let requests =
  [ (* signing in and out: the forms log themselves (they answer with a
       redirect either way) *)
    self_logged "POST /api/login" "Signed in"
  ; self_logged "POST /api/setup" "Set up the instance"
  ; self_logged "POST /api/invite" "Accepted an invite"
  ; logged "POST /api/logout" "Signed out"
  ; logged "POST /api/me/password" "Changed their password"
    (* accounts and invites *)
  ; logged "POST /api/users/add" "Added an account"
  ; logged "POST /api/users/permissions" "Changed a user's permissions"
  ; logged "POST /api/users/password" "Set a password"
  ; logged "POST /api/users/delete" "Deleted an account"
  ; logged "POST /api/invites" "Created an invite"
  ; logged "POST /api/invites/delete" "Revoked an invite"
    (* workspaces and their members *)
  ; logged "POST /api/workspaces/add" "Created a workspace"
  ; logged "POST /api/workspaces/delete" "Deleted a workspace"
  ; logged "POST /api/workspaces/restore" "Restored a workspace"
  ; logged "POST /api/workspaces/hold" "Changed a legal hold"
  ; logged "POST /api/workspaces/visibility" "Changed visibility"
  ; logged "POST /api/workspaces/weight" "Changed pipeline weight"
  ; logged "POST /api/workspaces/pause" "Paused or resumed a workspace"
  ; logged "POST /api/workspaces/strategy" "Changed strategy"
  ; logged "POST /api/workspaces/delivery" "Changed delivery"
  ; logged "POST /api/workspaces/start" "Started the workspace"
  ; logged "POST /api/workspaces/clone" "Made a workspace from another"
    (* the library of modes *)
  ; logged "POST /api/modes" "Saved a mode to the library"
  ; logged "POST /api/modes/delete" "Deleted a mode from the library"
  ; logged "POST /api/workspaces/members/set" "Set member access"
  ; logged "POST /api/workspaces/members/remove" "Removed a member"
    (* the instance's pipeline *)
  ; logged "POST /api/pause" "Paused everything"
  ; logged "POST /api/resume" "Resumed everything"
    (* a workspace's feed and sources *)
  ; logged "POST /api/reset-feed" "Rewound the feed"
  ; logged "POST /api/flag" "Flagged a post"
  ; logged "POST /api/sources/feed" "Added a feed"
  ; logged "POST /api/sources/remove" "Removed a source"
  ; logged "PUT /api/sources/upload" "Uploaded a file"
    (* a source document itself, opened from a citation *)
  ; logged "GET /api/doc" "Opened a document"

    (* routine work on the pipeline *)
  ; routine "POST /api/bump" "Bumped a document"
  ; routine "POST /api/drop" "Dropped a document"
  ; routine "POST /api/reset-boost" "Reset a document's priority"
  ; routine "POST /api/retry" "Retried failed tasks"
  ; routine "POST /api/post" "Posted the next item"
    (* the lab: trying modes changes nothing published *)
  ; routine "POST /api/lab/draft" "Edited the lab draft"
  ; routine "POST /api/lab/trial" "Ran a trial"
  ; routine "POST /api/lab/trial/rerun" "Wrote a trial's posts or syntheses again"
  ; routine "PUT /api/lab/files" "Added a test file to the lab"
  ; routine "POST /api/lab/files/delete" "Removed a test file from the lab"
  ]

let all = [ sign_in; set_up; accept_invite; export_audit ] @ requests

let find action = List.find_opt (fun a -> a.action = action) all

let of_request ~meth ~path =
  let action = meth ^ " " ^ path in
  match find action, meth with
  | Some a, _ -> Some a
  | None, "GET" -> None
  | None, _ -> Some (logged action action)

let logged_request ~meth ~path =
  match of_request ~meth ~path with
  | Some { keep = Logged; _ } as a -> a
  | _ -> None

let label action =
  find action
  |> Option.fold ~none:action ~some:(fun a -> a.label)
