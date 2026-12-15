(* Types shared across the pipeline, store and server. *)

type strategy = Spread | Random | Synthesis

val strategy_name      : strategy -> string
val strategy_of_string : string -> strategy option

(* How a workspace's posts reach its feed: one at a time, at a steady rate
   (Drip), or a document's all together once it is done (At_once). *)
type delivery = Drip | At_once

val delivery_name      : delivery -> string
val delivery_of_string : string -> delivery option

type doc_hash = DocHash of string

(* A workspace's id: its own type, so it can't be mixed up with a document
   id, a chunk or a task (all ints too). *)
type workspace_id = WorkspaceId of int

(* The workspace everything starts in, and that a fresh database creates. *)
val default_workspace : workspace_id

(* Lifecycle of a doc, stored in docs.status. *)
module Doc_status : sig
  type t =
    | Pending      (* registered, nothing queued yet *)
    | Processing   (* work queued or running *)
    | Done         (* last pass found no new POIs *)
    | Failed       (* has dead-lettered tasks; retry to resume *)
    | Removed      (* no source holds this content any more *)

  val all       : t list
  val to_string : t -> string
  val of_string : string -> t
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
module Boost : sig
  type t = Up | Normal | Down

  (* serving order; also how it is stored in docs.boost *)
  val to_int    : t -> int
  val of_int    : int -> t
  val to_string : t -> string
end

(* An account is the owner, who may do everything, or a user, who may do
   what it is granted: Permissions across the instance, and an Access to
   each workspace it is a member of. *)
module Role : sig
  type t = Owner | User
  val to_string : t -> string
  val of_string : string -> t option
end

(* What a user may be granted across the instance (the owner has both):
   managing users (accounts, invites, these permissions; not passwords,
   which are the owner's), and creating workspaces (managing those). *)
module Permission : sig
  type t = Manage_users | Create_workspaces
  val all            : t list
  val to_string      : t -> string
  val of_string      : string -> t option
  val list_to_string : t list -> string   (* stored: comma-separated, in [all]'s order *)
  val list_of_string : string -> t list
end

(* Who reads a workspace besides its members: nobody (private), every
   signed-in user (internal), or anyone (public). *)
module Visibility : sig
  type t = Private | Internal | Public
  val to_string : t -> string
  val of_string : string -> t option
end

(* What a member may do in one workspace: manager (sources, pipeline,
   members) > editor (uploads, flags) > reader. *)
module Access : sig
  type t = Manager | Editor | Reader
  val to_string : t -> string
  val of_string : string -> t option
  val at_least  : t -> t -> bool          (* [at_least have need] *)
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
  | Set_boost   of int * Boost.t  (* doc id *)
  | Retry_failed of int option  (* doc id; None = every dead-lettered task *)
  | Recompile_flagged           (* a dweet was flagged: re-pass docs marked needs_recompile *)
  | Workspace_resumed           (* a paused workspace resumed: its tasks can be taken again *)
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
  src_name     : string;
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
  paused          : bool ref;
  commands        : command Eio.Stream.t;
  llm_active_docs : int list ref;
  llm_status      : (string * string) list ref;  (* backend url -> breaker state, for the admin UI *)
  source_status   : source_status list ref;      (* configured sources, for the admin UI *)
}

type config = {
  llm_api_key       : string;  (* "" = none; from DWITTER_LLM_API_KEY; sent to every backend *)
  ocr_model         : string;
  embed_model       : string;    (* for points by meaning (Meaning); on the first backend *)
  local_concurrency : int;     (* runners for non-LLM work: hashing, pdftotext, mutool *)
  llm_backends      : llm_backend list;
  db_path           : string;
  data_dir          : string;   (* everything dwitter owns: db, docs, caches *)
  port              : int;
  verbose           : bool;
  lang_map          : (string * string) list;
}
