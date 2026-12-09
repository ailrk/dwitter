(* Units of pipeline work: what they are, how they are stored and ordered. *)

open Types

type kind =
  | Extract
  | Render
  | OcrPage       of { page_n : int }   (* 1-based page of the doc's PDF *)
  | CompileChunk  of { chunk_idx : int; total : int }
  | GenerateDweet of { poi_id : int }
  | EmbedPoi      of { poi_id : int }
  | Synthesize    of { poi_id : int }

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
end

val needs_llm : kind -> bool
val kind_name : kind -> string

(* Stored kind names, for SQL that filters on one kind. *)
module Name : sig
  val ocr_page      : string
  val compile_chunk : string
  val synthesize    : string
end

val stage_priority       : kind -> int
val display_priority     : kind -> int
val sql_case             : column:string -> default:int -> (kind -> int) -> string
val payload_of_kind      : kind -> string
val kind_of_name_payload : string -> string -> kind option
