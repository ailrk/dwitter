(* The value of [all] whose name ([to_string]) is [s]. *)
let of_name all to_string s = List.find_opt (fun x -> to_string x = s) all

type strategy = Spread | Random | Synthesis

let strategy_name = function
  | Spread -> "spread"
  | Random -> "random"
  | Synthesis -> "synthesis"

let strategy_of_string = of_name [ Spread; Random; Synthesis ] strategy_name

type delivery = Drip | At_once

let delivery_name = function
  | Drip -> "drip"
  | At_once -> "at_once"

let delivery_of_string = of_name [ Drip; At_once ] delivery_name

type doc_hash = DocHash of string

(* A workspace's id: its own type, so it can't be mixed up with a document
   id, a chunk or a task (all ints too). *)
type workspace_id = WorkspaceId of int

(* The workspace everything starts in, and that a fresh database creates. *)
let default_workspace = WorkspaceId 1

(* Lifecycle of a doc, stored in docs.status. *)
module Doc_status = struct
  type t =
    | Pending      (* registered, nothing queued yet *)
    | Processing   (* work queued or running *)
    | Done         (* last pass found no new POIs *)
    | Failed       (* has dead-lettered tasks; retry to resume *)
    | Removed      (* no source holds this content any more *)

  let all = [ Pending; Processing; Done; Failed; Removed ]

  let to_string = function
    | Pending -> "pending"
    | Processing -> "processing"
    | Done -> "done"
    | Failed -> "failed"
    | Removed -> "removed"

  let of_string s =
    match of_name all to_string s with
    | Some t -> t
    | None -> failwith ("unknown doc status: " ^ s)
end

type doc = {
  file_name : string;
  file_path : string;
  hash      : doc_hash;
}

(* A point: its core (the claim, its tags, where it comes from) and the
   fields its workspace's mode declares, by name. *)
type poi = {
  fact   : string;
  tags   : string list;
  fields : (string * Field.value) list;
  cite   : Cite.t option;   (* its quote, found in the document, and page *)
}

type synthesis = {
  id          : int;
  content     : string;
  tags        : string list;
  source_pois : int list;
  source_docs : string list;
  created_at  : float;
  diagram     : string option;
}

type dweet = {
  id           : int;
  content      : string;
  tags         : string list;
  source_doc   : string;
  created_at   : float;
  diagram      : string option;
  doc_position : float option;
}

(* One entry in the LLM pool.  concurrency = number of parallel slots. *)
type llm_backend = {
  url              : string;
  model            : string;
  concurrency      : int;
  reasoning_effort : string option;  (* sent as reasoning_effort on chat calls; None = not sent *)
}

(* A doc's standing in the queue, set from the admin UI: [Up] docs are
   served before [Normal] ones, [Down] docs only when nothing else waits.
   It lasts until the doc's queued work runs out. *)
module Boost = struct
  type t = Up | Normal | Down

  (* serving order; also how it is stored in docs.boost *)
  let to_int = function
    | Up -> -1
    | Normal -> 0
    | Down -> 1

  let of_int n = if n < 0 then Up else if n > 0 then Down else Normal

  let to_string = function
    | Up -> "up"
    | Normal -> "normal"
    | Down -> "down"
end

(* What an account may do across the instance.  An owner does anything.  An
   account manager manages accounts — users only — and sees no workspace: it
   can't grant membership either, or it could let itself in.  A user's rights
   come from its memberships (Access).  Accounts are managed downwards, so an
   account manager can't touch an owner or another account manager. *)
module Role = struct
  type t = Owner | User

  let to_string = function
    | Owner -> "owner"
    | User -> "user"

  let of_string = of_name [ Owner; User ] to_string
end

module Permission = struct
  type t = Manage_users | Create_workspaces

  let all = [ Manage_users; Create_workspaces ]

  let to_string = function
    | Manage_users -> "manage_users"
    | Create_workspaces -> "create_workspaces"

  let of_string = of_name all to_string

  (* as the users table keeps them: "manage_users,create_workspaces" *)
  let list_to_string ps = String.concat "," (List.map to_string (List.filter (fun p -> List.mem p ps) all))
  let list_of_string s = List.filter_map of_string (String.split_on_char ',' s)
end

(* Who reads a workspace besides its members: nobody (private), every
   signed-in user (internal), or anyone (public). *)
module Visibility = struct
  type t = Private | Internal | Public

  let to_string = function
    | Private -> "private"
    | Internal -> "internal"
    | Public -> "public"

  let of_string = of_name [ Private; Internal; Public ] to_string
end

(* What a member may do in one workspace: a manager runs it (sources,
   pipeline, members), an editor adds to it (uploads, flags), a reader
   reads it. *)
module Access = struct
  type t = Manager | Editor | Reader

  let to_string = function
    | Manager -> "manager"
    | Editor -> "editor"
    | Reader -> "reader"

  let of_string = of_name [ Manager; Editor; Reader ] to_string

  let rank = function
    | Manager -> 3
    | Editor -> 2
    | Reader -> 1

  (* [at_least have need]: [have] allows what [need] does *)
  let at_least have need = rank have >= rank need
end

(* Where a caller's own access reaches. *)
type reach =
  | Everywhere                        (* an owner: manages every workspace *)
  | Memberships of int                (* a user: its account's memberships *)
  | Only of (workspace_id * Access.t) (* a bot: its token's workspace *)

(* Who a request is from.  [account]: the stored account; None for the
   built-in owner of --owner-password and for a bot's API token, which are
   stored nowhere. *)
type who = {
  account     : int option;
  name        : string;
  role        : Role.t;
  permissions : Permission.t list;   (* a user's; the owner's are all *)
  reach       : reach;
}

(* Admin actions, sent by the server and handled by the pipeline as soon as
   they arrive (also while paused). *)
type command =
  | Set_boost of int * Boost.t   (* doc id *)
  | Retry_failed of int option   (* doc id; None = every dead-lettered task *)
  | Recompile_flagged            (* a dweet was flagged: re-pass docs marked needs_recompile *)
  | Workspace_resumed            (* a paused workspace resumed: its tasks can be taken again *)
  | Add_source    of { workspace : workspace_id; spec : string; reply : (string, string) result Eio.Promise.u }
      (* a spec from the admin UI: checked, watched and stored; -> its name *)
  | Remove_source of { workspace : workspace_id; name : string; reply : (unit, string) result Eio.Promise.u }
      (* a source added from the admin UI *)
  | Create_workspace  of { name : string; reply : (workspace_id, string) result Eio.Promise.u }
      (* made, and its inbox watched *)
  | Delete_workspace  of { workspace : workspace_id; reply : (unit, string) result Eio.Promise.u }
      (* its sources stop and its docs are removed; purged after the undo window *)
  | Restore_workspace of { workspace : workspace_id; reply : (unit, string) result Eio.Promise.u }
      (* within the undo window: its sources are watched again *)
  | Start_workspace of { workspace : workspace_id; mode : [ `Library of string | `Draft ]; reply : (int, string) result Eio.Promise.u }
      (* a library mode, or its lab draft, fixed on it for good, its lab
         cleared and its documents read; -> how many were queued *)
  | Start_trial of {
      workspace : workspace_id;
      by        : string;
      docs      : int list;
      chunks    : int;   (* per doc; 0: all *)
      reply     : (int, string) result Eio.Promise.u;
    }
      (* its lab draft tried on [docs], output kept apart; -> the trial *)
  | Rerun_trial of {
      workspace : workspace_id;
      trial     : int;
      stage     : [ `Posts | `Syntheses ];
      reply     : (unit, string) result Eio.Promise.u;
    }
      (* a trial's posts, or its syntheses, written again with the draft as it is now *)
  | Clone_workspace of { from : workspace_id; name : string; reply : (workspace_id * string list, string) result Eio.Promise.u }
      (* a new workspace, in setup, with [from]'s sources and inbox files
         (linked, not copied); -> it, and what couldn't be carried over *)

(* One pipeline log line, as fields: the terminal pads them into columns,
   the admin UI lays them out itself (a browser's CJK glyphs are not exactly
   two monospace cells wide, so padding with spaces can't align there). *)
type log_entry = {
  log_doc : string;   (* doc name, shortened; or "(gc)", "(watcher)", ... *)
  log_tag : string;   (* stage / event *)
  log_msg : string;
}

(* Adding a file to a source from the admin UI: [upload ~name body], where
   [body f] feeds the file's bytes to [f].  Never replaces an existing
   file; raises on I/O errors. *)
type upload_error =
  | Upload_exists             (* a file with that name is already there *)
  | Upload_invalid of string  (* the name or kind of file isn't accepted *)
  | Upload_failed of string   (* the storage behind the source refused it or
                                 couldn't be reached (a bucket) *)

type upload = name:string -> ((string -> unit) -> unit) -> (unit, upload_error) result

(* A configured source as the watcher last saw it, for the admin UI. *)
type source_status = {
  src_name      : string;
  src_workspace : workspace_id;
  src_interval : float;          (* seconds between listings *)
  src_keeps    : bool;           (* entries leaving the listing are kept (feeds) *)
  src_entries  : int;            (* entries in its last successful listing *)
  src_last_ok  : float;          (* time of that listing; 0 = none yet *)
  src_error    : string;         (* "" when the last listing succeeded *)
  src_upload   : upload option;  (* None: it takes no uploads (a feed) *)
}

(* Shared mutable state between the pipeline and server.
   Created once in main and passed to both. *)
type pipeline_control = {
  paused           : bool ref;
  commands         : command Eio.Stream.t;
  llm_active_docs  : int list ref;
  llm_status       : (string * string) list ref;  (* backend url -> breaker state, for the admin UI *)
  source_status    : source_status list ref;      (* configured sources, for the admin UI *)
}

type config = {
  llm_api_key          : string;  (* "" = none; from DWITTER_LLM_API_KEY; sent to every backend *)
  ocr_model            : string;
  embed_model          : string;
  local_concurrency    : int;     (* runners for non-LLM work: hashing, pdftotext, mutool *)
  llm_backends         : llm_backend list;
  db_path              : string;
  data_dir             : string;   (* everything dwitter owns: db, docs, caches *)
  port                 : int;
  verbose              : bool;
  lang_map             : (string * string) list;
}
