open Types

type kind =
  | Extract
  | Render
  | OcrPage       of { page_n : int; page_path : string }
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
module Status = struct
  type t =
    | Pending     (* queued *)
    | Running
    | Done
    | Failed      (* dead-lettered after its attempts ran out *)
    | Cancelled   (* its doc was removed; revived if the content returns *)

  let all = [Pending; Running; Done; Failed; Cancelled]

  let to_string = function
    | Pending -> "pending" | Running -> "running" | Done -> "done"
    | Failed -> "failed" | Cancelled -> "cancelled"
end

(* Which resource a task needs: an LLM slot, or only local CPU / processes
   (hashing, pdftotext, mutool). *)
let needs_llm = function
  | OcrPage _ | CompileChunk _ | GenerateDweet _ | EmbedPoi _ | Synthesize _ -> true
  | Extract | Render -> false

let kind_name = function
  | Extract         -> "extract"
  | Render          -> "render"
  | OcrPage _       -> "ocr_page"
  | CompileChunk _  -> "compile_chunk"
  | GenerateDweet _ -> "generate_dweet"
  | EmbedPoi _      -> "embed_poi"
  | Synthesize _    -> "synthesize"

let payload_of_kind = function
  | OcrPage { page_n; page_path } ->
    `Assoc [("page_n", `Int page_n); ("page_path", `String page_path)]
    |> Yojson.Basic.to_string
  | CompileChunk { chunk_idx; total } ->
    `Assoc [("chunk_idx", `Int chunk_idx); ("total", `Int total)]
    |> Yojson.Basic.to_string
  | GenerateDweet { poi_id } | EmbedPoi { poi_id } | Synthesize { poi_id } ->
    `Assoc [("poi_id", `Int poi_id)]
    |> Yojson.Basic.to_string
  | _ -> "{}"

let kind_of_name_payload name payload =
  let open Yojson.Basic.Util in
  let j = try Yojson.Basic.from_string payload with _ -> `Assoc [] in
  match name with
  | "extract"         -> Some Extract
  | "render"          -> Some Render
  | "ocr_page"        ->
    (try Some (OcrPage {
      page_n    = j |> member "page_n"    |> to_int;
      page_path = j |> member "page_path" |> to_string;
    }) with _ -> None)
  | "compile_chunk"   ->
    (try Some (CompileChunk {
      chunk_idx = j |> member "chunk_idx" |> to_int;
      total     = j |> member "total"     |> to_int;
    }) with _ -> None)
  | "generate_dweet"  ->
    (try Some (GenerateDweet { poi_id = j |> member "poi_id" |> to_int }) with _ -> None)
  | "embed_poi"       ->
    (try Some (EmbedPoi      { poi_id = j |> member "poi_id" |> to_int }) with _ -> None)
  | "synthesize"      ->
    (try Some (Synthesize    { poi_id = j |> member "poi_id" |> to_int }) with _ -> None)
  | _ -> None
