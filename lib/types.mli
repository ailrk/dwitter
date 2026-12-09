(* Types shared across the pipeline, store and server. *)

type strategy = Spread | Focused | Random | Synthesis
val strategy_name : strategy -> string
val strategy_of_string : string -> strategy option
type doc_hash = DocHash of string
module Doc_status :
  sig
    type t = Pending | Processing | Done | Failed | Removed
    val all : t list
    val to_string : t -> string
    val of_string : string -> t
  end
type doc = { file_name : string; file_path : string; hash : doc_hash; }
type page = { page_n : int; file_path : string; content : string; }
type poi = {
  fact : string;
  why : string;
  hook : string;
  tags : string list;
}
type synthesis = {
  id : int;
  content : string;
  tags : string list;
  source_pois : int list;
  source_docs : string list;
  created_at : float;
  diagram : string option;
}
type dweet = {
  id : int;
  content : string;
  tags : string list;
  source_doc : string;
  created_at : float;
  diagram : string option;
  doc_position : float option;
}
type llm_backend = {
  url : string;
  model : string;
  concurrency : int;
  reasoning_effort : string option;
}
module Boost :
  sig
    type t = Up | Normal | Down
    val to_int : t -> int
    val of_int : int -> t
    val to_string : t -> string
  end
type command =
    Set_boost of int * Boost.t
  | Retry_failed of int option
  | Recompile_flagged
type log_entry = { log_doc : string; log_tag : string; log_msg : string; }
type source_status = {
  src_name : string;
  src_interval : float;
  src_keeps : bool;
  src_entries : int;
  src_last_ok : float;
  src_error : string;
}
type pipeline_control = {
  paused : bool ref;
  commands : command Eio.Stream.t;
  strategy : strategy ref;
  llm_active_docs : int list ref;
  llm_status : (string * string) list ref;
  source_status : source_status list ref;
}
type config = {
  llm_api_key : string;
  ocr_model : string;
  local_concurrency : int;
  embed_model : string;
  llm_backends : llm_backend list;
  db_path : string;
  port : int;
  verbose : bool;
  lang_map : (string * string) list;
  compile_prompt : string;
  dweet_prompt : string;
  synthesize_prompt : string;
  admin_password : string;
}
