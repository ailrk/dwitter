(* Units of pipeline work: what they are, how they are stored and ordered. *)

open Types

type kind =
  | Extract
  | Render
  | OcrPage       of { page_n : int }   (* 1-based page of the doc's PDF *)
  | CompileChunk  of { chunk_idx : int }
  | GenerateDweet of { poi_id : int }
  | Synthesize    of { poi_id : int }
  | Embed                               (* vectors for the doc's points that lack one *)
  (* the lab: a mode tried on a document, its output kept apart (Lab) *)
  | TrialCompile  of { trial_id : int; chunk_idx : int }   (* points from one chunk *)
  | TrialPost     of { trial_id : int; point_id : int }    (* a post from one trial point *)
  | TrialSynthesize of { trial_id : int; point_id : int }  (* a synthesis from a trial point and others *)

type t = {
  id     : int;
  doc    : doc;
  doc_id : int;
  kind   : kind;
}

(* Lifecycle of a task, stored in tasks.status. *)
module Status : sig
  type t =
    | Pending     (* queued *)
    | Running
    | Done
    | Failed      (* dead-lettered after its attempts ran out *)
    | Cancelled   (* its doc was removed; revived if the content returns *)

  val all       : t list
  val to_string : t -> string
  val of_string : string -> t option
end

val needs_llm : kind -> bool
(* A trial's task makes nothing of its doc's own, so it never decides the
   doc's state. *)
val is_trial  : kind -> bool
val kind_name : kind -> string

(* Stored kind names, for SQL that filters on one kind. *)
module Name : sig
  val ocr_page      : string
  val compile_chunk : string
  val synthesize    : string
  val embed         : string
  val trial_compile : string
  val trial_post    : string
  val trial_synthesize : string
  val trial_list    : string   (* every trial kind, quoted, for SQL: IN (...) *)
end

val stage_priority       : kind -> int
val display_priority     : kind -> int
val sql_case             : column:string -> default:int -> (kind -> int) -> string
val payload_of_kind      : kind -> string
val kind_of_name_payload : string -> string -> kind option
