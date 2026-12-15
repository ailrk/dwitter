(* The SQLite store: docs, tasks, POIs, dweets, syntheses, source entries. *)

open Types

type t = {
  db             : Sqlite3.db;
  mutable in_txn : bool;
}

val max_task_attempts : int
val open_db           : string -> t

(* --- Docs --- *)
(* A doc is its content (hash) within a workspace; everything else
   addresses it by id. *)
val insert_doc           : t -> workspace:workspace_id -> source:string -> doc -> unit
val set_doc_location     : t -> int -> source:string -> file_name:string -> file_path:string -> unit
val get_doc_id           : t -> workspace:workspace_id -> doc_hash -> int option
val get_doc_by_id        : t -> int -> doc option
val update_doc_status    : t -> int -> Doc_status.t -> unit
val get_pass_count       : t -> int -> int
val increment_pass_count : t -> int -> unit
val start_pass           : t -> int -> unit
val new_pois_this_pass   : t -> int -> int

(* --- Tasks --- *)
val insert_task         : t -> doc_id:int -> kind:Task.kind -> int
val insert_tasks        : t -> doc_id:int -> Task.kind list -> int list
val mark_task_running   : t -> int -> unit
val mark_task_done      : t -> int -> unit
val record_task_failure : t -> int -> string -> [> `Dead | `Retry of int ]
val reset_running_tasks : t -> unit
val count_kind_tasks    : t -> int -> string -> int
val next_chunk_idx      : t -> int -> int
val any_task_exists     : t -> int -> bool
val failed_task_count   : t -> int -> int
val pending_task_count  : t -> int -> int
val load_pending_tasks  : t -> Task.t list
val requeue_failed      : t -> doc_id:int option -> Task.t list

(* --- Workspaces --- *)
val workspaces : t -> (workspace_id * string) list   (* not deleted: (id, name), Default first *)

type workspace = {
  ws_id         : workspace_id;
  ws_name       : string;
  ws_deleted_at : float option;
  ws_legal_hold : bool;
  ws_visibility : Visibility.t;
  ws_weight     : int;            (* its share of the pipeline's turns, 1-100 *)
  ws_paused     : bool;           (* its tasks wait *)
  ws_strategy   : strategy;       (* which of its docs goes next *)
  ws_delivery   : delivery;       (* how its posts reach its feed *)
}

val add_workspace         : t -> name:string -> workspace_id option   (* None: name taken *)
val all_workspaces        : t -> (workspace * int) list   (* deleted ones too; with live docs *)
val get_workspace         : t -> workspace_id -> workspace option
val set_workspace_deleted : t -> workspace_id -> float option -> unit
val set_legal_hold        : t -> workspace_id -> bool -> unit
val set_visibility        : t -> workspace_id -> Visibility.t -> unit
val set_weight            : t -> workspace_id -> int -> unit
val set_paused            : t -> workspace_id -> bool -> unit
val set_strategy          : t -> workspace_id -> strategy -> unit
val set_delivery          : t -> workspace_id -> delivery -> unit
val live_workspaces       : t -> workspace list   (* not deleted *)
val doc_workspace         : t -> int -> workspace_id option
val workspaces_to_purge   : t -> before:float -> workspace_id list   (* deleted before, not held *)

(* A workspace and everything it owned (docs and all made from them, its
   entries and added sources; extracted texts no other doc holds).  Its
   files are the caller's. *)
val purge_workspace : t -> workspace_id -> unit

(* --- The lab (storage only; what a trial does is Lab's and the pipeline's) --- *)
val lab_draft     : t -> workspace_id -> string option          (* the mode being worked on, as JSON *)
val set_lab_draft : t -> workspace_id -> by:string -> string -> unit

type trial = {
  trial_id        : int;
  trial_workspace : workspace_id;
  trial_mode      : string;   (* the mode tried, as JSON, as it was *)
  trial_docs      : int list;
  trial_chunks    : int;      (* per doc; 0: all *)
  trial_at        : float;
  trial_by        : string;
}

val insert_trial : t -> workspace_id -> by:string -> mode:string -> docs:int list -> chunks:int -> int
val get_trial         : t -> int -> trial option
val workspace_trials  : t -> workspace_id -> trial list   (* newest first *)
val insert_trial_point : t -> trial:int -> doc_id:int -> chunk_idx:int -> poi -> int
val get_trial_point   : t -> int -> (int * poi) option   (* (its trial, the point) *)
val trial_points      : t -> int -> (int * int * int * poi) list   (* (id, doc id, chunk, point) *)
val insert_trial_post : t -> trial:int -> point_id:int -> dweet -> unit
val trial_posts       : t -> int -> (int * (string * string option)) list   (* point id -> (content, diagram) *)
val insert_trial_synthesis : t -> trial:int -> point_id:int -> sources:int list -> synthesis -> unit
(* seed point -> (the points it was written from, the seed first; content, diagram) *)
val trial_syntheses   : t -> int -> (int * (int list * string * string option)) list
val trial_waiting     : t -> int -> kind:string -> int   (* its tasks of a kind, waiting or running *)
val trial_synthesis_started : t -> int -> bool            (* asked for, or made *)
(* Posts or syntheses of a trial cleared (and their tasks) to be written
   again; the trial's mode becomes [mode]. *)
val reset_trial_stage : t -> int -> mode:string -> [ `Posts | `Syntheses ] -> unit
(* A trial's tasks: (waiting or running, failed). *)
val trial_progress    : t -> int -> int * int
(* A workspace's trials and all they made, but its [keep] newest. *)
val delete_trials     : ?keep:int -> t -> workspace_id -> unit
(* its trials, draft and test files: it has started; -> the test files' paths *)
val clear_lab         : t -> workspace_id -> string list
(* The lab's test files: documents marked lab, which nothing listing a
   workspace's documents sees (workspace_docs). *)
val add_lab_doc       : t -> workspace_id -> name:string -> path:string -> hash:doc_hash -> int
val lab_doc_ids       : t -> workspace_id -> int list
val delete_lab_docs   : ?id:int -> t -> workspace_id -> string list   (* -> their files' paths *)
(* Its docs whose text is in: (id, name, chunks). *)
val docs_with_text    : t -> workspace_id -> (int * string * int) list   (* id, name, its text's bytes *)

(* --- Modes (storage only; what a mode is, and the built-in ones, are Mode's) --- *)
val saved_modes        : t -> string list              (* the saved modes' JSON documents *)
val mode_savers        : t -> (string * (string * float)) list   (* id -> (saved by, when) *)
val save_mode          : t -> id:string -> by:string -> string -> unit   (* added, or replacing the same id *)
val delete_mode        : t -> string -> unit
val workspace_mode     : t -> workspace_id -> string option   (* its mode's JSON; None: in setup *)
(* Fixes [doc] as the workspace's mode, if it has none yet. *)
val set_workspace_mode : t -> workspace_id -> string -> unit

(* --- Users and invites (storage only; the rules are Auth's) --- *)
type user = {
  user_id      : int;
  user_name    : string;
  user_role    : Role.t;
  user_permissions : Permission.t list;
  user_created : float;
}

val list_users         : t -> user list
val count_users        : t -> int
val get_user           : t -> int -> user option
val user_login         : t -> string -> (user * string) option   (* by name, any case: with its hash *)
val user_password_hash : t -> int -> string option
val add_user           : t -> name:string -> role:Role.t -> password_hash:string -> int option  (* None: name taken *)
val set_user_permissions : t -> int -> Permission.t list -> unit
val set_user_password  : t -> int -> string -> unit
val delete_user        : t -> int -> unit

(* --- Audit log: who did what, when, where, how it went; append-only, kept
   a year (the database refuses otherwise), outliving its workspace --- *)
type audit_entry = {
  au_id        : int;
  au_at        : float;
  au_actor     : string;              (* account name, "bot <token id>", "" not signed in *)
  au_actor_id  : int option;          (* the account *)
  au_workspace : (workspace_id * string) option;   (* with its name then; None: the instance *)
  au_action    : string;
  au_target    : string;
  au_outcome   : string;              (* ok, refused, failed *)
  au_detail    : string;              (* why, when not ok *)
}
val add_audit        : t -> audit_entry -> unit   (* au_id is ignored *)
val audit_entries    :
  t -> scope:[ `All | `Workspace of workspace_id ] -> ?before:int -> limit:int -> unit -> audit_entry list
  (* newest first; [before]: older than that entry *)
val forget_old_audit : t -> int   (* entries past a year: -> how many *)

(* --- Memberships: what a user may do in a workspace --- *)
val membership        : t -> workspace:workspace_id -> user:int -> Access.t option
val set_membership    : t -> workspace:workspace_id -> user:int -> Access.t -> unit
val remove_membership : t -> workspace:workspace_id -> user:int -> unit
val members           : t -> workspace:workspace_id -> (user * Access.t) list   (* by name *)

type invite = {
  invite_id         : int;
  invite_membership : (workspace_id * Access.t) option;   (* given with the account *)
  invite_created    : float;
  invite_expires    : float;
}

val add_invite    :
  t -> token_hash:string -> ?membership:workspace_id * Access.t -> expires_at:float -> unit -> unit
  (* clears expired ones *)
val list_invites  : t -> invite list                       (* unexpired, newest first *)
val get_invite    : t -> int -> invite option
val find_invite   : t -> token_hash:string -> invite option  (* unexpired *)
val delete_invite : t -> int -> unit

(* --- Settings --- *)
val get_setting : t -> string -> string option
val set_setting : t -> string -> string -> unit

(* --- Sources added from the admin UI --- *)
val added_sources : t -> (workspace_id * string * string) list   (* (workspace, name, spec), oldest first *)
val add_source    : t -> workspace:workspace_id -> name:string -> spec:string -> unit
val remove_source : t -> workspace:workspace_id -> name:string -> unit

(* --- Source entries --- *)
type source_entry = {
  se_id          : string;
  se_name        : string;
  se_fingerprint : string;
  se_hash        : doc_hash;
  se_path        : string;
}

val load_source_entries : t -> workspace:workspace_id -> source:string -> source_entry list
val save_source_entry   : t -> workspace:workspace_id -> source:string -> source_entry -> unit
val delete_source_entry : t -> workspace:workspace_id -> source:string -> entry_id:string -> unit

(* What a source holds, for the admin UI: each entry with its doc.  Newest
   first. *)
type source_file = {
  sf_name   : string;
  sf_doc_id : int;
  sf_status : Doc_status.t;
  sf_posts  : int;    (* dweets made from its doc *)
}

val source_files : t -> workspace:workspace_id -> source:string -> source_file list

(* --- Garbage collection: Liveness's inputs, Gc's deletions --- *)

(* A task that can still run, with its doc: a root for Liveness. *)
type root_task = {
  rt_doc_id   : int;
  rt_hash     : doc_hash;
  rt_has_text : bool;            (* the doc's full text is stored *)
  rt_kind     : Task.kind;
  rt_status   : Task.Status.t;   (* never Done *)
}

val root_tasks                   : ?hash:doc_hash -> t -> root_task list
val entry_paths                  : t -> int -> string list   (* a doc's local copies *)
val entry_owners                 : t -> (string * doc_hash) list
val docs_with_pages              : t -> (int * doc_hash) list
val delete_doc_pages             : t -> int -> int

(* Removed docs that nothing refers to (no POIs, posts or syntheses), once
   removed before [before]: deleted with their tasks, text and page texts.
   -> docs deleted *)
val evict_removed_docs           : t -> before:float -> int

(* Free pages in the database file: (free, all).  [reclaim_free_space]
   returns up to [max_pages] of them to the disk -> bytes returned (0 unless
   the database is in incremental auto-vacuum mode, as new ones are). *)
val db_pages                     : t -> int * int
val reclaim_free_space           : t -> max_pages:int -> int
val repair_lost_ocr_pages        : t -> int
val delete_source_entries_except : t -> sources:(workspace_id * string) list -> unit   (* (workspace, name) *)

(* --- Doc lifecycle --- *)
val get_doc_status      : t -> int -> Doc_status.t option
val mark_doc_removed    : t -> int -> int
val mark_task_pending   : t -> int -> unit
val mark_task_dead      : t -> int -> string -> unit
val reset_ocr_as_failed : t -> int -> error:string -> unit
val mark_task_cancelled : t -> int -> unit
val revive_doc          : t -> int -> Task.t list
val live_docs           : t -> (int * workspace_id * doc_hash * string) list   (* id, workspace, hash, source *)

(* --- POIs --- *)
val chunk_pois             : t -> int -> int -> (int * poi) list   (* doc id, chunk: its points, with ids *)
val insert_poi             : t -> int -> int -> poi -> int   (* doc id, chunk *)
val update_poi             : t -> int -> poi -> unit
val get_poi_by_id          : t -> int -> poi option
val mark_poi_synthesized   : t -> int -> unit
(* Vectors of points by an embedding model (Meaning) *)
val set_poi_vectors        : t -> model:string -> (int * float array) list -> unit
val pois_without_vector    : t -> doc_id:int -> model:string -> (int * poi) list
val docs_without_vectors   : t -> workspace_id -> model:string -> int list   (* none with an embed task waiting *)
val poi_vector             : t -> int -> model:string -> float array option
val workspace_vectors      : t -> workspace_id -> model:string -> (int * int * float array) list   (* point, its doc, vector *)
val mark_pois_synthesized  : t -> int list -> unit
val max_synthesis_overlap  : t -> int list -> (int * int) option
val get_chunk_corrections  : t -> int -> int -> string list
val flag_dweet             : t -> int -> string -> unit
val docs_needing_recompile : t -> (int * doc) list
val set_needs_recompile    : t -> int -> bool -> unit
val set_doc_boost          : t -> int -> Boost.t -> unit
val get_all_boosts         : t -> (int * Boost.t) list
val set_doc_lang           : t -> int -> string -> unit
val get_doc_lang           : t -> int -> string

(* --- Synthesis candidates --- *)
(* A workspace's points ready for a synthesis, as (point, doc); [vectors]: the
   embedding model of a synthesis from other documents. *)
val find_synthesis_seeds     : t -> workspace_id -> vectors:string option -> limit:int -> (int * int) list
val find_same_doc_companions : t -> int -> limit:int -> int list

(* --- Syntheses --- *)
val insert_synthesis :
  t ->
  source_pois:int list ->
  source_doc_ids:int list ->
  source_docs:string list ->
  synthesis ->
  synthesis

(* --- Dweets --- *)
val insert_dweet  : t -> poi_id:int -> doc_id:int -> dweet -> dweet

(* --- Filter search --- *)
(* What the filter search offers: doc names, tags, source labels. *)
type filter_hits = {
  hit_docs    : string list;
  hit_tags    : string list;
  hit_sources : string list;
}

val search_filters :
  t ->
  cache:(float * workspace_id * filter_hits) option ref ->
  workspace:workspace_id ->
  source_label:(string -> string) ->   (* how a source's name is shown *)
  query:string ->
  filter_hits

(* Names of the sources docs are in (docs.source). *)
val doc_source_names : t -> string list

(* --- Poster (feed posting queue) --- *)
val dequeue_spread : t -> workspace:workspace_id -> dweet option   (* its next: from its doc posted from least recently *)
val queued_of_done_docs : t -> workspace:workspace_id -> dweet list  (* of its docs that are done, doc by doc *)
val mark_posted    : t -> int -> unit
val reset_feed     : t -> workspace:workspace_id -> unit   (* its posted dweets queued again *)

(* --- OCR text cache --- *)
val save_doc_text : t -> doc_hash -> string -> string -> unit
val get_doc_text  : t -> doc_hash -> string option
val has_doc_text  : t -> doc_hash -> bool

(* --- OCR page accumulation (for fan-in coordination) --- *)
val save_page_text  : t -> int -> int -> string -> bool
val get_page_texts  : t -> int -> (int * string) list
val leading_pages   : t -> int -> string list
val join_pages      : string list -> string
val doc_text_so_far : t -> doc_id:int -> doc_hash -> (string * bool) option
(* a POI with its chunk's index, its document's name and id, and the
   document's text so far *)
val poi_source      : t -> int -> (poi * int * string * int * string) option

(* --- Pipeline status (for UI) --- *)
type doc_status_row = {
  doc_id         : int;
  file_name      : string;
  doc_status     : Doc_status.t;
  active_kind    : string;
  pending        : int;
  running        : int;
  done_count     : int;
  failed         : int;
  poi_count      : int;
  dweet_count    : int;
  queue_priority : int;
  pending_kinds  : (string * int) list;
  error          : string;
  updated_at     : float;
  source         : string;   (* the source its location is in *)
  boost          : Boost.t;
  workspace      : workspace_id;
}

type feed_item = {
  fi_type         : string;
  fi_id           : int;
  fi_content      : string;
  fi_tags         : string list;
  fi_source_doc   : string;
  fi_source_docs  : string list;
  fi_doc_ids      : int list;      (* dweet: its doc; synthesis: its source docs *)
  fi_sources      : string list;   (* names of the sources its docs are in *)
  fi_workspace    : workspace_id;
  fi_created_at   : float;         (* for posted dweets: when they were posted *)
  fi_diagram      : string option;
  fi_doc_position : float option;  (* 0.0–1.0 fraction through the doc; None for syntheses *)
  fi_fields       : (string * Field.value) list;   (* a dweet's point's fields *)
  fi_cite         : Cite.t option;                 (* and where it comes from *)
}

(* Position of an item in the feed's publishing order: (created_at, type, id).
   Posted dweets have created_at = posted_at (see [mark_posted]); type and id
   break ties, so the order is total and a cursor names exactly one place. *)
module Cursor : sig
  type t = float * string * int

  val of_item   : feed_item -> t
  val to_string : t -> string
  val of_string : string -> t option
  val compare   : t -> t -> int
end

val get_feed :
  t ->
  ?cursor:[ `Before of Cursor.t | `After of Cursor.t ] ->
  ?workspace:workspace_id ->       (* only items made in it *)
  limit:int ->
  offset:int ->
  item_type:string option ->
  tags:string list ->
  docs:string list ->
  ?sources:string list ->          (* source names: items from docs in one of them *)
  unit ->
  feed_item list
val random_feed_item : ?workspace:workspace_id -> t -> feed_item option
val get_item_by_id   : t -> int -> string -> feed_item option

type stats = {
  doc_total      : int;
  doc_processing : int;
  doc_done       : int;
  doc_failed     : int;
  doc_removed    : int;
  task_pending   : int;
  task_running   : int;
  task_done      : int;
  task_failed    : int;
  poi_count      : int;
  dweet_queued   : int;
  dweet_posted   : int;
  dweet_flagged  : int;
  synth_count    : int;
  docs_by_source : ((workspace_id * string) * int) list;   (* (workspace, source name) -> docs not removed *)
}

val empty_stats : stats
(* Changes whenever another connection commits: the same, nothing changed. *)
val data_version : t -> int
val get_stats   : t -> stats
val get_workspace_stats : t -> workspace_id -> stats   (* of one workspace's docs, and all made from them *)

type leaderboard_row = {
  lb_doc_id : int;
  lb_name   : string;
  lb_total  : int;
  lb_kinds  : (string * int) list;
}

val get_leaderboard     : t -> leaderboard_row list
val get_pipeline_status : t -> doc_status_row list
