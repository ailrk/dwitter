(* The SQLite store: docs, tasks, POIs, dweets, syntheses, source entries. *)

type t = { db : Sqlite3.db; has_vec : bool; mutable in_txn : bool; }
(* has_vec: the sqlite-vec extension loaded (POI embeddings available) *)
val max_task_attempts : int
val open_db : string -> t
val insert_doc : t -> source:string -> Types.doc -> unit
val set_doc_location :
  t ->
  Types.doc_hash ->
  source:string -> file_name:string -> file_path:string -> unit
val get_doc_id : t -> Types.doc_hash -> int option
val get_doc_by_id : t -> int -> Types.doc option
val update_doc_status :
  t -> Types.doc_hash -> Types.Doc_status.t -> unit
val get_pass_count : t -> Types.doc_hash -> int
val increment_pass_count : t -> Types.doc_hash -> unit
val start_pass : t -> Types.doc_hash -> unit
val new_pois_this_pass : t -> Types.doc_hash -> int
val insert_task : t -> doc_id:int -> kind:Task.kind -> int
val insert_tasks : t -> doc_id:int -> Task.kind list -> int list
val mark_task_running : t -> int -> unit
val mark_task_done : t -> int -> unit
val record_task_failure : t -> int -> string -> [> `Dead | `Retry of int ]
val reset_running_tasks : t -> unit
val task_kind_exists : t -> int -> string -> bool
val any_task_exists : t -> int -> bool
val failed_task_count : t -> int -> int
val pending_task_count : t -> int -> int
val load_pending_tasks : t -> Task.t list
val requeue_failed : t -> doc_id:int option -> Task.t list
type source_entry = {
  se_id : string;
  se_name : string;
  se_fingerprint : string;
  se_hash : Types.doc_hash;
  se_path : string;
}
val load_source_entries : t -> source:string -> source_entry list
val save_source_entry : t -> source:string -> source_entry -> unit
val delete_source_entry : t -> source:string -> entry_id:string -> unit
val doc_needs_source : t -> Types.doc_hash -> bool
val entry_paths : t -> Types.doc_hash -> string list
val needed_entry_paths : t -> string list
val work_dir_hashes : t -> string list
val delete_doc_pages : t -> int -> int
val prune_doc_pages : t -> int
val delete_source_entries_except : t -> sources:string list -> unit
val get_doc_status : t -> int -> Types.Doc_status.t option
val mark_doc_removed : t -> int -> int
val mark_task_pending : t -> int -> unit
val mark_task_dead : t -> int -> string -> unit
val reset_ocr_as_failed : t -> int -> error:string -> unit
val mark_task_cancelled : t -> int -> unit
val revive_doc : t -> int -> Task.t list
val live_docs : t -> (int * Types.doc_hash * string) list
val insert_poi_merge :
  t -> Types.doc_hash -> int -> Types.poi -> int option
val get_poi_by_id : t -> int -> Types.poi option
val mark_poi_synthesized : t -> int -> unit
val mark_pois_synthesized : t -> int list -> unit
val max_synthesis_overlap : t -> int list -> (int * int) option
val get_chunk_corrections : t -> Types.doc_hash -> int -> string list
val flag_dweet : t -> int -> string -> unit
val docs_needing_recompile : t -> (int * Types.doc) list
val set_needs_recompile : t -> Types.doc_hash -> bool -> unit
val set_doc_boost : t -> int -> Types.Boost.t -> unit
val get_all_boosts : t -> (int * Types.Boost.t) list
val set_doc_lang : t -> int -> string -> unit
val get_doc_lang : t -> int -> string
val get_poi_chunk :
  t -> int -> (Types.poi * string * string * int) option
val upsert_poi_vec : t -> int -> string -> unit
val find_synthesis_seeds : t -> limit:int -> (int * int) list
val find_same_doc_companions : t -> int -> limit:int -> int list
val insert_synthesis :
  t ->
  source_pois:int list ->
  source_doc_ids:int list ->
  source_docs:string list ->
  Types.synthesis -> Types.synthesis
val recent_syntheses :
  ?limit:int -> ?offset:int -> t -> Types.synthesis list
val insert_dweet :
  t -> poi_id:int -> doc_id:int -> Types.dweet -> Types.dweet
val recent_dweets :
  ?limit:int -> ?offset:int -> t -> Types.dweet list
val search_filters :
  t ->
  cache:(float * string list * string list) option ref ->
  query:string -> string list * string list
val queued_count : t -> int
val dequeue_spread : t -> Types.dweet option
val mark_posted : t -> int -> unit
val reset_feed : t -> unit
val save_doc_text : t -> Types.doc_hash -> string -> string -> unit
val get_doc_text : t -> Types.doc_hash -> string option
val save_page_text : t -> int -> int -> string -> bool
val count_ocr_tasks : t -> int -> int
val count_saved_pages : t -> int -> int
val get_page_texts : t -> int -> (int * string) list
type doc_status_row = {
  doc_id : int;
  file_name : string;
  doc_status : Types.Doc_status.t;
  active_kind : string;
  pending : int;
  running : int;
  done_count : int;
  failed : int;
  poi_count : int;
  dweet_count : int;
  queue_priority : int;
  pending_kinds : (string * int) list;
  error : string;
  updated_at : float;
  source : string;
  boost : Types.Boost.t;
}
type feed_item = {
  fi_type : string;
  fi_id : int;
  fi_content : string;
  fi_tags : string list;
  fi_source_doc : string;
  fi_source_docs : string list;
  fi_doc_ids : int list;
  fi_created_at : float;
  fi_diagram : string option;
  fi_doc_position : float option;
}
module Cursor :
  sig
    type t = float * string * int
    val of_item : feed_item -> t
    val to_string : t -> string
    val of_string : string -> t option
    val compare : 'a -> 'a -> int
  end
val get_feed :
  t ->
  ?cursor:[< `After of 'a & float * string * int
           | `Before of 'b & float * string * int ] ->
  limit:int ->
  offset:int ->
  item_type:string option ->
  tags:string list -> docs:string list -> unit -> feed_item list
val random_feed_item : t -> feed_item option
val get_item_by_id : t -> int -> string -> feed_item option
type stats = {
  doc_total : int;
  doc_processing : int;
  doc_done : int;
  doc_failed : int;
  doc_removed : int;
  task_pending : int;
  task_running : int;
  task_done : int;
  task_failed : int;
  poi_count : int;
  dweet_queued : int;
  dweet_posted : int;
  dweet_flagged : int;
  synth_count : int;
  docs_by_source : (string * int) list;
}
val empty_stats : stats
val get_stats : t -> stats
type leaderboard_row = {
  lb_doc_id : int;
  lb_name : string;
  lb_total : int;
  lb_kinds : (string * int) list;
}
val get_leaderboard : t -> leaderboard_row list
val get_pipeline_status : t -> doc_status_row list
