open Types

type kind =
  | Extract
  | Render
  | OcrPage       of { page_n : int }   (* 1-based page of the doc's PDF *)
  | CompileChunk  of { chunk_idx : int }
  | GenerateDweet of { poi_id : int }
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
    | Pending -> "pending"
    | Running -> "running"
    | Done -> "done"
    | Failed -> "failed"
    | Cancelled -> "cancelled"

  let of_string s = List.find_opt (fun t -> to_string t = s) all
end

(* Which resource a task needs: an LLM slot, or only local CPU / processes
   (hashing, pdftotext, mutool). *)
let needs_llm = function
  | OcrPage _ | CompileChunk _ | GenerateDweet _ | Synthesize _ -> true
  | Extract | Render -> false

let kind_name = function
  | Extract         -> "extract"
  | Render          -> "render"
  | OcrPage _       -> "ocr_page"
  | CompileChunk _  -> "compile_chunk"
  | GenerateDweet _ -> "generate_dweet"
  | Synthesize _    -> "synthesize"

(* One representative of each kind, for anything that iterates over kinds. *)
let all_kinds =
  [ Extract
  ; Render
  ; OcrPage { page_n = 0 }
  ; CompileChunk { chunk_idx = 0 }
  ; GenerateDweet { poi_id = 0 }
  ; Synthesize { poi_id = 0 }
  ]

(* Stored kind names, for SQL that filters on one kind. *)
module Name = struct
  let ocr_page      = kind_name (OcrPage { page_n = 0 })
  let compile_chunk = kind_name (CompileChunk { chunk_idx = 0 })
  let synthesize    = kind_name (Synthesize { poi_id = 0 })
end

(* Within a doc, later stages go first so work drains towards posts:
   generate/synthesize, then compile, OCR, render, extract. *)
let stage_priority = function
  | GenerateDweet _ | Synthesize _ -> 1
  | CompileChunk _                 -> 2
  | OcrPage _                      -> 3
  | Render                         -> 4
  | Extract                        -> 5

(* Coarser grouping shown in the admin panel as p1..p4. *)
let display_priority = function
  | GenerateDweet _ | Synthesize _ -> 1
  | CompileChunk _                 -> 2
  | OcrPage _ | Render             -> 3
  | Extract                        -> 4

(* SQL `CASE <column> WHEN '<name>' THEN <f kind> ... ELSE <default> END`,
   so queries order by the same priorities as the scheduler. *)
let sql_case ~column ~default f =
  let branch k = Printf.sprintf "WHEN '%s' THEN %d" (kind_name k) (f k) in
  let branches = all_kinds |> List.map branch |> String.concat " " in
  Printf.sprintf "CASE %s %s ELSE %d END" column branches default

let payload_of_kind kind =
  let one key n = Yojson.Basic.to_string (`Assoc [ (key, `Int n) ]) in
  match kind with
  | OcrPage { page_n } -> one "page_n" page_n
  | CompileChunk { chunk_idx } -> one "chunk_idx" chunk_idx
  | GenerateDweet { poi_id } -> one "poi_id" poi_id
  | Synthesize { poi_id } -> one "poi_id" poi_id
  | Extract | Render -> "{}"

let kind_of_name_payload name payload =
  let open Yojson.Basic.Util in
  let json = try Yojson.Basic.from_string payload with _ -> `Assoc [] in
  let int key = json |> member key |> to_int in
  (* a kind like [sample], with its fields from the payload *)
  let with_payload sample =
    match sample with
    | Extract -> Extract
    | Render -> Render
    | OcrPage _ -> OcrPage { page_n = int "page_n" }
    | CompileChunk _ -> CompileChunk { chunk_idx = int "chunk_idx" }
    | GenerateDweet _ -> GenerateDweet { poi_id = int "poi_id" }
    | Synthesize _ -> Synthesize { poi_id = int "poi_id" }
  in
  match List.find_opt (fun k -> kind_name k = name) all_kinds with
  | None -> None
  | Some sample -> (try Some (with_payload sample) with _ -> None)
