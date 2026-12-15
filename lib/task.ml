open Types

type kind =
  | Extract
  | Render
  | OcrPage       of { page_n : int }   (* 1-based page of the doc's PDF *)
  | CompileChunk  of { chunk_idx : int }
  | GenerateDweet of { poi_id : int }
  | Synthesize    of { poi_id : int }
  | Embed                               (* vectors for the doc's points that lack one *)
  (* the lab: a mode tried on a document, output kept apart (Lab) *)
  | TrialCompile  of { trial_id : int; chunk_idx : int }
  | TrialPost     of { trial_id : int; point_id : int }
  | TrialSynthesize of { trial_id : int; point_id : int }   (* a synthesis from a trial point and others *)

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
  | OcrPage _ | CompileChunk _ | GenerateDweet _ | Synthesize _ | Embed | TrialCompile _ | TrialPost _ | TrialSynthesize _ -> true
  | Extract | Render -> false

(* A trial's task: it makes nothing of the doc's own, so it never decides
   the doc's state. *)
let is_trial = function
  | TrialCompile _ | TrialPost _ | TrialSynthesize _ -> true
  | Extract | Render | OcrPage _ | CompileChunk _ | GenerateDweet _ | Synthesize _ | Embed -> false

let kind_name = function
  | Extract         -> "extract"
  | Render          -> "render"
  | OcrPage _       -> "ocr_page"
  | CompileChunk _  -> "compile_chunk"
  | GenerateDweet _ -> "generate_dweet"
  | Synthesize _    -> "synthesize"
  | Embed           -> "embed"
  | TrialCompile _  -> "trial_compile"
  | TrialPost _     -> "trial_post"
  | TrialSynthesize _ -> "trial_synthesize"

(* One representative of each kind, for anything that iterates over kinds. *)
let all_kinds =
  [ Extract
  ; Render
  ; OcrPage { page_n = 0 }
  ; CompileChunk { chunk_idx = 0 }
  ; GenerateDweet { poi_id = 0 }
  ; Synthesize { poi_id = 0 }
  ; Embed
  ; TrialCompile { trial_id = 0; chunk_idx = 0 }
  ; TrialPost { trial_id = 0; point_id = 0 }
  ; TrialSynthesize { trial_id = 0; point_id = 0 }
  ]

(* Stored kind names, for SQL that filters on one kind. *)
module Name = struct
  let ocr_page      = kind_name (OcrPage { page_n = 0 })
  let compile_chunk = kind_name (CompileChunk { chunk_idx = 0 })
  let synthesize    = kind_name (Synthesize { poi_id = 0 })
  let embed         = kind_name Embed
  let trial_compile = kind_name (TrialCompile { trial_id = 0; chunk_idx = 0 })
  let trial_post    = kind_name (TrialPost { trial_id = 0; point_id = 0 })
  let trial_synthesize = kind_name (TrialSynthesize { trial_id = 0; point_id = 0 })
  (* for SQL: IN (<this>) *)
  let trial_list =
    String.concat ", " (List.map (Printf.sprintf "'%s'") [ trial_compile; trial_post; trial_synthesize ])
end

(* Within a doc, later stages go first so work drains towards posts:
   generate/synthesize, then compile, OCR, render, extract. *)
let stage_priority = function
  | GenerateDweet _ | Synthesize _ | Embed | TrialPost _ | TrialSynthesize _ -> 1
  | CompileChunk _ | TrialCompile _              -> 2
  | OcrPage _                      -> 3
  | Render                         -> 4
  | Extract                        -> 5

(* Coarser grouping shown in the admin panel as p1..p4. *)
let display_priority = function
  | GenerateDweet _ | Synthesize _ | Embed | TrialPost _ | TrialSynthesize _ -> 1
  | CompileChunk _ | TrialCompile _              -> 2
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
  | TrialCompile { trial_id; chunk_idx } ->
      Yojson.Basic.to_string (`Assoc [ ("trial_id", `Int trial_id); ("chunk_idx", `Int chunk_idx) ])
  | TrialPost { trial_id; point_id } | TrialSynthesize { trial_id; point_id } ->
      Yojson.Basic.to_string (`Assoc [ ("trial_id", `Int trial_id); ("point_id", `Int point_id) ])
  | Extract | Render | Embed -> "{}"

let kind_of_name_payload name payload =
  let open Yojson.Basic.Util in
  let json = try Yojson.Basic.from_string payload with _ -> `Assoc [] in
  let int key = json |> member key |> to_int in
  (* a kind like [sample], with its fields from the payload *)
  let with_payload sample =
    match sample with
    | Extract -> Extract
    | Render -> Render
    | Embed -> Embed
    | OcrPage _ -> OcrPage { page_n = int "page_n" }
    | CompileChunk _ -> CompileChunk { chunk_idx = int "chunk_idx" }
    | GenerateDweet _ -> GenerateDweet { poi_id = int "poi_id" }
    | Synthesize _ -> Synthesize { poi_id = int "poi_id" }
    | TrialCompile _ -> TrialCompile { trial_id = int "trial_id"; chunk_idx = int "chunk_idx" }
    | TrialPost _ -> TrialPost { trial_id = int "trial_id"; point_id = int "point_id" }
    | TrialSynthesize _ -> TrialSynthesize { trial_id = int "trial_id"; point_id = int "point_id" }
  in
  match List.find_opt (fun k -> kind_name k = name) all_kinds with
  | None -> None
  | Some sample -> (try Some (with_payload sample) with _ -> None)
