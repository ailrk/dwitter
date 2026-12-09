(* Units of pipeline work: what they are, how they are stored and ordered. *)

type kind =
    Extract
  | Render
  | OcrPage of { page_n : int; }
  | CompileChunk of { chunk_idx : int; total : int; }
  | GenerateDweet of { poi_id : int; }
  | EmbedPoi of { poi_id : int; }
  | Synthesize of { poi_id : int; }
type t = { id : int; doc : Types.doc; doc_id : int; kind : kind; }
module Status :
  sig
    type t = Pending | Running | Done | Failed | Cancelled
    val all : t list
    val to_string : t -> string
  end
val needs_llm : kind -> bool
val kind_name : kind -> string
module Name :
  sig
    val ocr_page : string
    val compile_chunk : string
    val synthesize : string
  end
val stage_priority : kind -> int
val display_priority : kind -> int
val sql_case : column:string -> default:int -> (kind -> int) -> string
val payload_of_kind : kind -> string
val kind_of_name_payload : string -> string -> kind option
