type strategy = Spread | Focused | Random | Synthesis

let strategy_name = function
  | Spread    -> "spread"
  | Focused   -> "focused"
  | Random    -> "random"
  | Synthesis -> "synthesis"

let strategy_of_string = function
  | "spread"    -> Some Spread
  | "focused"   -> Some Focused
  | "random"    -> Some Random
  | "synthesis" -> Some Synthesis
  | _           -> None

type doc_hash = DocHash of string [@@deriving show, eq]

(* Lifecycle of a doc, stored in docs.status. *)
module Doc_status = struct
  type t =
    | Pending      (* registered, nothing queued yet *)
    | Processing   (* work queued or running *)
    | Done         (* last pass found no new POIs *)
    | Failed       (* has dead-lettered tasks; retry to resume *)
    | Removed      (* no source holds this content any more *)

  let all = [Pending; Processing; Done; Failed; Removed]

  let to_string = function
    | Pending -> "pending" | Processing -> "processing" | Done -> "done"
    | Failed -> "failed" | Removed -> "removed"

  let of_string s =
    match List.find_opt (fun t -> to_string t = s) all with
    | Some t -> t
    | None   -> failwith ("unknown doc status: " ^ s)
end

type doc = {
  file_name : string;
  file_path : string;
  hash      : doc_hash;
} [@@deriving show]

type page = {
  page_n    : int;
  file_path : string;
  content   : string;
} [@@deriving show]

type poi = {
  fact : string;
  why  : string;
  hook : string;
  tags : string list;
} [@@deriving show]

type synthesis = {
  id          : int;
  content     : string;
  tags        : string list;
  source_pois : int list;
  source_docs : string list;
  created_at  : float;
  diagram     : string option;
} [@@deriving show]

type dweet = {
  id           : int;
  content      : string;
  tags         : string list;
  source_doc   : string;
  created_at   : float;
  diagram      : string option;
  doc_position : float option;
} [@@deriving show]

(* One entry in the LLM pool.  concurrency = number of parallel slots. *)
type llm_backend = {
  url              : string;
  model            : string;
  concurrency      : int;
  reasoning_effort : string option;  (* sent as reasoning_effort on chat calls; None = not sent *)
} [@@deriving show]

(* A doc's standing in the queue, set from the admin UI: [Up] docs are
   served before [Normal] ones, [Down] docs only when nothing else waits.
   It lasts until the doc's queued work runs out. *)
module Boost = struct
  type t = Up | Normal | Down

  (* serving order; also how it is stored in docs.boost *)
  let to_int = function Up -> -1 | Normal -> 0 | Down -> 1
  let of_int n = if n < 0 then Up else if n > 0 then Down else Normal
  let to_string = function Up -> "up" | Normal -> "normal" | Down -> "down"
end

(* Admin actions, sent by the server and handled by the pipeline as soon as
   they arrive (also while paused). *)
type command =
  | Set_boost   of int * Boost.t  (* doc id *)
  | Retry_failed of int option  (* doc id; None = every dead-lettered task *)
  | Recompile_flagged           (* a dweet was flagged: re-pass docs marked needs_recompile *)

(* Shared mutable state between the pipeline and server.
   Created once in main and passed to both. *)
(* One pipeline log line, as fields: the terminal pads them into columns,
   the admin UI lays them out itself (a browser's CJK glyphs are not exactly
   two monospace cells wide, so padding with spaces can't align there). *)
type log_entry = {
  log_doc : string;   (* doc name, shortened; or "(gc)", "(watcher)", ... *)
  log_tag : string;   (* stage / event *)
  log_msg : string;
}

(* A configured source as the watcher last saw it, for the admin UI. *)
type source_status = {
  src_name     : string;
  src_interval : float;          (* seconds between listings *)
  src_keeps    : bool;           (* entries leaving the listing are kept (feeds) *)
  src_entries  : int;            (* entries in its last successful listing *)
  src_last_ok  : float;          (* time of that listing; 0 = none yet *)
  src_error    : string;         (* "" when the last listing succeeded *)
}

type pipeline_control = {
  paused           : bool ref;
  commands         : command Eio.Stream.t;
  strategy         : strategy ref;
  llm_active_docs  : int list ref;
  llm_status       : (string * string) list ref;  (* backend url -> breaker state, for the admin UI *)
  source_status    : source_status list ref;      (* configured sources, for the admin UI *)
}

type config = {
  llm_url              : string;  (* OpenAI-compatible base URL; derived from first backend *)
  llm_api_key          : string [@opaque];  (* "" = none; from DWITTER_LLM_API_KEY *)
  ocr_model            : string;
  local_concurrency    : int;     (* runners for non-LLM work: hashing, pdftotext, mutool *)
  llm_model            : string;  (* derived from first backend *)
  llm_reasoning_effort : string option;  (* of the backend in use; None = field not sent *)
  embed_model          : string;
  llm_backends         : llm_backend list;
  db_path              : string;
  port                 : int;
  verbose              : bool;
  lang_map             : (string * string) list;
  compile_prompt       : string;
  dweet_prompt         : string;
  synthesize_prompt    : string;
  admin_password       : string;  (* empty = no auth required *)
} [@@deriving show]
