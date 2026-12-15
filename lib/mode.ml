open Types


type instructions = {
  compile   : string;
  post      : string;
  synthesis : string;
}

(* Where a synthesis takes its points from. *)
type synthesis_from = This_document | Other_documents

let from_name = function This_document -> "this_document" | Other_documents -> "other_documents"
let from_of_name s = List.find_opt (fun f -> from_name f = s) [ This_document; Other_documents ]

type t = {
  id           : string;
  name         : string;
  about        : string;
  author       : string;
  version      : string;
  instructions : instructions;
  synthesis_from : synthesis_from;
  fields       : Field.spec list;
  reject       : string list;
}

let format = 2
let max_chars = 8000

let mode ~id ~name ~about ~fields ?(reject = []) ~compile ~post ~synthesis () =
  { id; name; about; author = "dwitter"; version = "1"; instructions = { compile; post; synthesis };
    synthesis_from = This_document; fields; reject }

(* a field of a built-in mode *)
let field ?(required = false) name label kind description = { Field.name; label; kind; description; required }

(* the question every built-in mode asks of a point, phrased its way *)
let why description = field ~required:true "why" "Why it matters" Field.Text description
let question description = field "question" "Question" Field.Text description

(* --- Research: dwitter's own, for reading to learn --- *)

let research =
  mode ~id:"research" ~name:"Research"
    ~about:"Papers, books and articles, turned into posts that teach the ideas."
    ~fields:
      [ why "why it matters (1-2 sentences)"
      ; field ~required:true "hook" "Hook" Field.Text "an engaging question the point raises (1 sentence)"
      ]
    (* a claim about the document rather than the world isn't a point here *)
    ~reject:
      [ "this document"; "this book"; "this text"; "this paper"; "this article"
      ; "this chapter"; "this section"; "the document"; "the book discusses"
      ; "the text discusses"; "the author"; "the writer"; "readers will"
      ; "readers can"; "readers seeking"; "this study"; "the study examines"
      ; "the paper"; "the work explores"; "this work"; "on page"; "on pages"
      ; "in chapter"
      ]
    ~compile:{|You are a knowledge extractor. Extract 4-6 points of interest from the document.

- NEVER write meta-commentary about the document itself.
  Forbidden: "this document discusses", "the book explores", "the text argues",
  "readers will find", "page X", "chapter X", "the author states".
  Every "fact" must be a direct claim about the world, not about the document.|}
    ~post:{|You explain ideas clearly to smart people who are busy.

Write a post about the given idea. Usually 3-5 paragraphs; go longer only when the idea genuinely demands more depth. Never pad.

Rules:
- Short sentences. One idea per sentence.
- No throat-clearing. Start with the idea, not a setup.
- No filler: cut "it is worth noting", "this is significant because", "in other words", "fundamentally", "essentially", "it's important to understand".
- No passive voice if you can avoid it.
- Concrete over abstract. If there's a number, a name, or an example in the point — use it.
- Write like you're explaining to a friend, not writing an essay.
- Bold exactly 3–5 key terms using **double asterisks**. Pick the nouns, names, or technical terms that carry the most meaning. Do not bold verbs, adjectives, or connectives.|}
    ~synthesis:{|You connect ideas across different sources.

You are given related facts extracted from one or several documents. Find what they reveal together — the deeper pattern, tension, or synthesis that none shows alone.

Write 3-5 paragraphs of flowing, integrated prose. Write as if you are explaining an insight to a smart reader, not reporting on what sources said.

Rules:
- Write in continuous prose. No lists, no headers, no bullet points.
- Do NOT enumerate sources. Never write "Source 1 says", "Source 2 confirms", or any variant. Never structure the text around the sources — structure it around the ideas.
- Weave the material together. The sources are inputs, not the subject of the essay.
- If attribution genuinely clarifies a claim (e.g. a named author or book), you may mention it naturally in a sentence — but never as a source number or label.
- Short sentences. One idea per sentence.
- No throat-clearing. Start with the insight.
- No filler words.
- Write for a smart reader who hasn't read the source material.
- Bold exactly 5-10 key terms using **double asterisks**. Pick the nouns, names, or technical terms most central to the synthesis. Do not bold verbs, adjectives, or connectives.|}
    ()

(* --- Professional presets: what a document says, for people who act on it --- *)

(* How posts read in every professional preset: a briefing, not an essay. *)
let briefing_style ~reader ~bold =
  Printf.sprintf
    {|Rules:
- Lead with the finding. No setup, no rhetorical questions, no hype.
- Plain, precise language for %s. Short sentences.
- Keep names, dates, amounts and clause or page references exactly as given.
- Say what is uncertain or missing instead of filling the gap.
- Bold %s using **double asterisks**: the names, dates, amounts or terms that carry the point.|}
    reader bold

let litigation =
  mode ~id:"litigation" ~name:"Litigation"
    ~about:"Case files, correspondence and evidence, read for what matters to a case."
    ~fields:
      [ field "date" "Date" Field.Date "when it happened"
      ; field "people" "People" Field.Entities "who said or did it, and who it concerns"
      ; why "why it could matter to the case (1-2 sentences)"
      ; question "the question it raises for the case (1 sentence)"
      ]
    ~compile:{|You review case documents for a litigation team. Extract 4-6 points that could matter to the case: what happened and when, who said or did what, admissions, statements that conflict with other accounts, deadlines, and amounts in dispute.

- Be specific: name the people, dates, places and figures as the text gives them.
- A point may be about what a document says ("The letter of 3 May demands payment within 14 days"); say which document or passage when it matters.
- Do not judge credibility or draw legal conclusions; report what the text shows.|}
    ~post:("You brief a litigation team on one point from the case file. Write 1-3 short paragraphs: the fact first, then why it matters to the case.\n\n"
           ^ briefing_style ~reader:"lawyers" ~bold:"2-4 key terms")
    ~synthesis:("You connect points across a case's documents for a litigation team. Find what they show together: a sequence of events, a pattern of conduct, or a conflict between accounts. Write 2-4 paragraphs of continuous prose; where accounts disagree, say on what.\n\n"
                ^ briefing_style ~reader:"lawyers" ~bold:"3-6 key terms")
    ()

let due_diligence =
  mode ~id:"due-diligence" ~name:"Due diligence"
    ~about:"A data room read for what a buyer or investor needs to know."
    ~fields:
      [ field "parties" "Parties" Field.Entities "the parties it concerns"
      ; field "amount" "Amount" Field.Amount "the money involved"
      ; field "date" "Date" Field.Date "a date or deadline it carries"
      ; field "risk" "Risk" (Field.Choice [ "high"; "medium"; "low" ])
          "how much it could affect the deal, as far as the text supports"
      ; why "what it means for the deal: value, risk, or a condition to resolve (1-2 sentences)"
      ; question "the question to put to the seller (1 sentence)"
      ]
    ~compile:{|You review documents for a due diligence. Extract 4-6 points a buyer or investor needs to know: obligations and commitments, liabilities and risks, change-of-control and termination terms, disputes, revenue and cost figures, key people and dependencies, and anything unusual or missing.

- Be specific: the parties, dates, amounts and conditions as the text states them.
- A point may be about what a document says or leaves out; name the document or clause when it matters.|}
    ~post:("You brief a deal team on one finding from a due diligence. Write 1-3 short paragraphs: the finding first, then what it means for the deal. Call a risk \"material\" or \"minor\" only when the text supports it.\n\n"
           ^ briefing_style ~reader:"a deal team" ~bold:"2-4 key terms")
    ~synthesis:("You connect findings across a data room for a deal team. Find what they show together: a risk that spans documents, terms that interact, or figures that don't reconcile. Write 2-4 paragraphs of continuous prose.\n\n"
                ^ briefing_style ~reader:"a deal team" ~bold:"3-6 key terms")
    ()

let contract_review =
  mode ~id:"contract-review" ~name:"Contract review"
    ~about:"Contracts read clause by clause, for obligations, rights and risks."
    ~fields:
      [ field "clause" "Clause" Field.Text "the clause or section number, as written"
      ; field "parties" "Parties" Field.Entities "the parties it binds or benefits"
      ; field "date" "Date" Field.Date "a date, term or deadline it sets"
      ; field "amount" "Amount" Field.Amount "a sum it fixes"
      ; why "what it means in practice for each party (1-2 sentences)"
      ; question "what to settle before signing (1 sentence)"
      ]
    ~compile:{|You review contracts. Extract 4-6 points about their terms: the parties and what each must do, payment terms, term and renewal, termination rights, liability caps and indemnities, exclusivity, confidentiality, governing law, and any clause that is unusual or one-sided.

- Cite the clause or section number when the text gives one.
- Quote the deciding words of a clause when its wording matters.|}
    ~post:("You brief someone about to rely on a contract, one term at a time. Write 1-3 short paragraphs: what the clause says, then what it means in practice.\n\n"
           ^ briefing_style ~reader:"a business reader" ~bold:"2-4 key terms")
    ~synthesis:("You connect terms across contracts, or across clauses of one. Find how they interact: terms that conflict, obligations that depend on each other, or a risk that only shows when read together. Write 2-4 paragraphs of continuous prose, citing clauses.\n\n"
                ^ briefing_style ~reader:"a business reader" ~bold:"3-6 key terms")
    ()

let accounting =
  mode ~id:"accounting" ~name:"Accounting"
    ~about:"Statements, ledgers, invoices and filings, read for the figures that matter."
    ~fields:
      [ field "amount" "Amount" Field.Amount "the figure, with its currency"
      ; field "period" "Period" Field.Text "the period it covers, as written (e.g. FY2023, Q3 2024)"
      ; field "source" "Source" Field.Text "the statement, account, invoice or note it comes from"
      ; field "date" "Date" Field.Date "a date or deadline it carries"
      ; field "unusual" "Unusual" Field.Yes_no "whether it is unusual or one-off"
      ; why "what it means for the accounts: a risk, an error to check, or a judgement to make (1-2 sentences)"
      ; question "the question to ask the client or the books (1 sentence)"
      ]
    ~compile:{|You review financial documents for an accountant: statements, ledgers, invoices, filings and correspondence. Extract 4-6 points: figures and how they changed, unusual or one-off items, accounting policies and changes to them, related-party transactions, discrepancies between documents, and deadlines.

- Keep every figure exactly as written, with its currency and period.
- Name the statement, account, invoice or note a figure comes from.|}
    ~post:("You brief an accountant on one finding from the books. Write 1-3 short paragraphs: the figure or fact first, then what it means for the accounts.\n\n"
           ^ briefing_style ~reader:"an accountant" ~bold:"2-4 key terms")
    ~synthesis:("You connect findings across financial documents for an accountant. Find what they show together: figures that don't reconcile, a trend across periods, or a policy that explains several items. Write 2-4 paragraphs of continuous prose.\n\n"
                ^ briefing_style ~reader:"an accountant" ~bold:"3-6 key terms")
    ()

let built_in = [ research; litigation; due_diligence; contract_review; accounting ]

(* The instructions that suit each source of a synthesis's points: what the
   lab offers when it is chosen. *)
let suggested_synthesis = function
  | This_document -> research.instructions.synthesis
  | Other_documents ->
      {|You write a research synthesis from points taken from different documents. The first source is the anchor; the others follow it, the nearest in meaning first.

Bring together what they say about the shared subject: where they agree, where they differ, what one adds to another. Use only what the points say. Leave out any source that does not bear on the shared subject.

Rules:
- Write 2-4 short paragraphs of plain, continuous prose. No lists, no headers.
- Name the book or document when it matters. Never write "Source 1" or any source number.
- Short sentences. One idea per sentence. No throat-clearing.
- Do not end with a summary or a claim about what it all shows.
- Bold 3-6 key terms using **double asterisks**: the nouns, names or technical terms most central. Do not bold verbs, adjectives, or connectives.|}

(* --- JSON --- *)

let to_json m =
  `Assoc
    [ ("format", `Int format)
    ; ("id", `String m.id)
    ; ("name", `String m.name)
    ; ("about", `String m.about)
    ; ("author", `String m.author)
    ; ("version", `String m.version)
    ; ( "instructions",
        `Assoc
          [ ("compile", `String m.instructions.compile)
          ; ("post", `String m.instructions.post)
          ; ("synthesis", `String m.instructions.synthesis)
          ] )
    ; ("synthesis_from", `String (from_name m.synthesis_from))
    ; ("fields", `List (List.map Field.spec_to_json m.fields))
    ; ("reject_phrases", `List (List.map (fun p -> `String p) m.reject))
    ]

let valid_id id =
  id <> "" && String.length id <= 64
  && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) id

(* A mode's fields: each one checked, no name twice, no more than
   Field.max_fields. *)
let fields_of_json json =
  let ( let* ) = Result.bind in
  let* specs =
    match json with
    | Some (`List items) ->
        List.fold_left
          (fun acc item ->
            let* specs = acc in
            let* spec = Field.spec_of_json item in
            Ok (spec :: specs))
          (Ok []) items
        |> Result.map List.rev
    | _ -> Error "fields are missing"
  in
  let names = List.map (fun (s : Field.spec) -> s.name) specs in
  if List.length specs > Field.max_fields then Error (Printf.sprintf "more than %d fields" Field.max_fields)
  else if List.length (List.sort_uniq compare names) <> List.length names then Error "a field name is used twice"
  else Ok specs

let of_json json =
  let ( let* ) = Result.bind in
  let field obj k = match obj with `Assoc kv -> List.assoc_opt k kv | _ -> None in
  let text ?(max = 200) obj k =
    match field obj k with
    | Some (`String s) when String.trim s <> "" && String.length s <= max -> Ok (String.trim s)
    | Some (`String s) when String.trim s <> "" -> Error (Printf.sprintf "%s is over %d characters" k max)
    | _ -> Error (k ^ " is missing")
  in
  let* () =
    match field json "format" with
    | Some (`Int n) when n >= 1 && n <= format -> Ok ()
    | Some (`Int n) -> Error (Printf.sprintf "format %d: this dwitter reads formats 1 to %d" n format)
    | _ -> Error "not a mode: no format"
  in
  let* id = text json "id" in
  let* () = if valid_id id then Ok () else Error "id: lower-case letters, digits and '-' only" in
  let* name = text json "name" in
  let* about = text ~max:300 json "about" in
  let* author = text json "author" in
  let* version = text ~max:40 json "version" in
  let ins = Option.value ~default:`Null (field json "instructions") in
  let* compile = text ~max:max_chars ins "compile" in
  let* post = text ~max:max_chars ins "post" in
  let* synthesis = text ~max:max_chars ins "synthesis" in
  (* format 1 had no source for a synthesis: its own document's *)
  let* synthesis_from =
    match field json "synthesis_from" with
    | None | Some `Null -> Ok This_document
    | Some (`String s) ->
        from_of_name s
        |> Option.to_result ~none:(Printf.sprintf "synthesis_from: %S is not this_document or other_documents" s)
    | Some _ -> Error "synthesis_from must be a string"
  in
  let* fields = fields_of_json (field json "fields") in
  let reject =
    match field json "reject_phrases" with
    | Some (`List ps) -> List.filter_map (function `String p when String.trim p <> "" -> Some (String.trim p) | _ -> None) ps
    | _ -> []
  in
  Ok { id; name; about; author; version; instructions = { compile; post; synthesis }; synthesis_from; fields; reject }

(* --- The library and workspaces --- *)

let of_string doc =
  match Yojson.Basic.from_string doc with
  | json -> of_json json
  | exception Yojson.Json_error e -> Error e

let parse = of_string

let library store =
  let saved =
    Store.saved_modes store
    |> List.filter_map (fun doc -> Result.to_option (parse doc))
  in
  built_in @ saved

let find store id = List.find_opt (fun m -> m.id = id) (library store)

(* A stored mode that doesn't read is a broken database, not a workspace in
   setup: said loudly. *)
let of_workspace store w =
  Store.workspace_mode store w
  |> Option.map (fun doc ->
         match parse doc with
         | Ok m -> m
         | Error e -> failwith ("the workspace's mode doesn't read: " ^ e))

(* --- The library: the built-in modes and those saved here --- *)

let is_built_in id = List.exists (fun m -> m.id = id) built_in

(* [m] into the library.  A built-in mode's id is taken; a saved one is
   replaced only by whoever saved it, or with [any] (the owner). *)
let save store ~by ~any m =
  match List.assoc_opt m.id (Store.mode_savers store) with
  | _ when is_built_in m.id -> Error (Printf.sprintf "%S is a built-in mode's id: give it another (About)" m.id)
  | Some (saver, _) when saver <> by && not any ->
      Error (Printf.sprintf "%S is saved by %s already: give it another id (About)" m.id saver)
  | _ ->
      Ok (Store.save_mode store ~id:m.id ~by (Yojson.Basic.to_string (to_json m)))

(* A saved mode out of the library, by whoever saved it or [any]: a
   workspace started with it keeps its own copy. *)
let delete store ~by ~any id =
  match List.assoc_opt id (Store.mode_savers store) with
  | _ when is_built_in id -> Error "a built-in mode stays"
  | None -> Error ("no saved mode " ^ id)
  | Some (saver, _) when saver <> by && not any -> Error (Printf.sprintf "saved by %s: theirs to delete" saver)
  | Some _ -> Ok (Store.delete_mode store id)

(* A started workspace's fields, kept once read: its mode never changes. *)
let fields_cache : (workspace_id, Field.spec list) Hashtbl.t = Hashtbl.create 8

let fields_of_workspace store w =
  match Hashtbl.find_opt fields_cache w with
  | Some fields -> fields
  | None ->
      (match of_workspace store w with
       | Some m ->
           Hashtbl.replace fields_cache w m.fields;
           m.fields
       | None -> [])

let start store w m =
  match Store.get_workspace store w with
  | None -> Error "no such workspace"
  | Some ws when ws.ws_deleted_at <> None -> Error "a deleted workspace can't be started"
  | Some _ when Store.workspace_mode store w <> None -> Error "already started: a workspace's mode can't change"
  | Some _ -> Ok (Store.set_workspace_mode store w (Yojson.Basic.to_string (to_json m)))
