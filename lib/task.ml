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

(* One representative of each kind, for anything that iterates over kinds. *)
let all_kinds = [
  Extract; Render;
  OcrPage { page_n = 0; page_path = "" };
  CompileChunk { chunk_idx = 0; total = 0 };
  GenerateDweet { poi_id = 0 }; EmbedPoi { poi_id = 0 }; Synthesize { poi_id = 0 };
]

(* Stored kind names, for SQL that filters on one kind. *)
module Name = struct
  let ocr_page      = kind_name (OcrPage { page_n = 0; page_path = "" })
  let compile_chunk = kind_name (CompileChunk { chunk_idx = 0; total = 0 })
  let synthesize    = kind_name (Synthesize { poi_id = 0 })
end

(* Within a doc, later stages go first so work drains towards posts:
   generate/synthesize, then embed, compile, OCR, render, extract. *)
let stage_priority = function
  | GenerateDweet _ | Synthesize _ -> 1
  | EmbedPoi _                     -> 2
  | CompileChunk _                 -> 3
  | OcrPage _                      -> 4
  | Render                         -> 5
  | Extract                        -> 6

(* Coarser grouping shown in the admin panel as p1..p4. *)
let display_priority = function
  | GenerateDweet _ | Synthesize _ | EmbedPoi _ -> 1
  | CompileChunk _                              -> 2
  | OcrPage _ | Render                          -> 3
  | Extract                                     -> 4

(* SQL `CASE <column> WHEN '<name>' THEN <f kind> ... ELSE <default> END`,
   so queries order by the same priorities as the scheduler. *)
let sql_case ~column ~default f =
  Printf.sprintf "CASE %s %s ELSE %d END" column
    (String.concat " " (List.map (fun k ->
       Printf.sprintf "WHEN '%s' THEN %d" (kind_name k) (f k)) all_kinds))
    default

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
  let int k = j |> member k |> to_int in
  match List.find_opt (fun k -> kind_name k = name) all_kinds with
  | None -> None
  | Some sample ->
    try Some (match sample with
      | Extract         -> Extract
      | Render          -> Render
      | OcrPage _       -> OcrPage { page_n = int "page_n";
                                     page_path = j |> member "page_path" |> to_string }
      | CompileChunk _  -> CompileChunk { chunk_idx = int "chunk_idx"; total = int "total" }
      | GenerateDweet _ -> GenerateDweet { poi_id = int "poi_id" }
      | EmbedPoi _      -> EmbedPoi      { poi_id = int "poi_id" }
      | Synthesize _    -> Synthesize    { poi_id = int "poi_id" })
    with _ -> None
