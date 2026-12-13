
type t = {
  version   : int;
  preset    : string;
  compile   : string;
  post      : string;
  synthesis : string;
}

type preset = {
  id      : string;
  name    : string;
  about   : string;
  initial : t;
}

let max_chars = 8000

let preset ~id ~name ~about ~compile ~post ~synthesis =
  { id; name; about; initial = { version = 0; preset = id; compile; post; synthesis } }

(* --- Research: dwitter's own, for reading to learn --- *)

let research =
  preset ~id:"research" ~name:"Research"
    ~about:"Papers, books and articles, turned into posts that teach the ideas."
    ~compile:{|You are a knowledge extractor. Extract 4-6 points of interest from the document.

- NEVER write meta-commentary about the document itself.
  Forbidden: "this document discusses", "the book explores", "the text argues",
  "readers will find", "page X", "chapter X", "the author states".
  Every "fact" must be a direct claim about the world, not about the document.
- "why": why the fact matters.
- "hook": an engaging question the fact raises.|}
    ~post:{|You explain ideas clearly to smart people who are busy.

Write a post about the given idea. Usually 3-5 paragraphs; go longer only when the idea genuinely demands more depth. Never pad.

Rules:
- Short sentences. One idea per sentence.
- No throat-clearing. Start with the idea, not a setup.
- No filler: cut "it is worth noting", "this is significant because", "in other words", "fundamentally", "essentially", "it's important to understand".
- No passive voice if you can avoid it.
- Concrete over abstract. If there's a number, a name, or an example in the Fact — use it.
- Write like you're explaining to a friend, not writing an essay.
- Bold exactly 3–5 key terms using **double asterisks**. Pick the nouns, names, or technical terms that carry the most meaning. Do not bold verbs, adjectives, or connectives.|}
    ~synthesis:{|You connect ideas across different sources.

You are given related facts extracted from multiple documents. Find what they reveal together — the deeper pattern, tension, or synthesis that none shows alone.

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
  preset ~id:"litigation" ~name:"Litigation"
    ~about:"Case files, correspondence and evidence, read for what matters to a case."
    ~compile:{|You review case documents for a litigation team. Extract 4-6 points that could matter to the case: what happened and when, who said or did what, admissions, statements that conflict with other accounts, deadlines, and amounts in dispute.

- Be specific: name the people, dates, places and figures as the text gives them.
- A point may be about what a document says ("The letter of 3 May demands payment within 14 days"); say which document or passage when it matters.
- Do not judge credibility or draw legal conclusions; report what the text shows.
- "why": why it could matter to the case.
- "hook": the question it raises for the case.|}
    ~post:("You brief a litigation team on one point from the case file. Write 1-3 short paragraphs: the fact first, then why it matters to the case.\n\n"
           ^ briefing_style ~reader:"lawyers" ~bold:"2-4 key terms")
    ~synthesis:("You connect points across a case's documents for a litigation team. Find what they show together: a sequence of events, a pattern of conduct, or a conflict between accounts. Write 2-4 paragraphs of continuous prose; where accounts disagree, say on what.\n\n"
                ^ briefing_style ~reader:"lawyers" ~bold:"3-6 key terms")

let due_diligence =
  preset ~id:"due-diligence" ~name:"Due diligence"
    ~about:"A data room read for what a buyer or investor needs to know."
    ~compile:{|You review documents for a due diligence. Extract 4-6 points a buyer or investor needs to know: obligations and commitments, liabilities and risks, change-of-control and termination terms, disputes, revenue and cost figures, key people and dependencies, and anything unusual or missing.

- Be specific: the parties, dates, amounts and conditions as the text states them.
- A point may be about what a document says or leaves out; name the document or clause when it matters.
- "why": what it means for the deal: value, risk, or a condition to resolve.
- "hook": the question to put to the seller.|}
    ~post:("You brief a deal team on one finding from a due diligence. Write 1-3 short paragraphs: the finding first, then what it means for the deal. Call a risk \"material\" or \"minor\" only when the text supports it.\n\n"
           ^ briefing_style ~reader:"a deal team" ~bold:"2-4 key terms")
    ~synthesis:("You connect findings across a data room for a deal team. Find what they show together: a risk that spans documents, terms that interact, or figures that don't reconcile. Write 2-4 paragraphs of continuous prose.\n\n"
                ^ briefing_style ~reader:"a deal team" ~bold:"3-6 key terms")

let contract_review =
  preset ~id:"contract-review" ~name:"Contract review"
    ~about:"Contracts read clause by clause, for obligations, rights and risks."
    ~compile:{|You review contracts. Extract 4-6 points about their terms: the parties and what each must do, payment terms, term and renewal, termination rights, liability caps and indemnities, exclusivity, confidentiality, governing law, and any clause that is unusual or one-sided.

- Cite the clause or section number when the text gives one.
- Quote the deciding words of a clause when its wording matters.
- "why": what the term means in practice for each party.
- "hook": the question to settle before signing.|}
    ~post:("You brief someone about to rely on a contract, one term at a time. Write 1-3 short paragraphs: what the clause says, then what it means in practice.\n\n"
           ^ briefing_style ~reader:"a business reader" ~bold:"2-4 key terms")
    ~synthesis:("You connect terms across contracts, or across clauses of one. Find how they interact: terms that conflict, obligations that depend on each other, or a risk that only shows when read together. Write 2-4 paragraphs of continuous prose, citing clauses.\n\n"
                ^ briefing_style ~reader:"a business reader" ~bold:"3-6 key terms")

let accounting =
  preset ~id:"accounting" ~name:"Accounting"
    ~about:"Statements, ledgers, invoices and filings, read for the figures that matter."
    ~compile:{|You review financial documents for an accountant: statements, ledgers, invoices, filings and correspondence. Extract 4-6 points: figures and how they changed, unusual or one-off items, accounting policies and changes to them, related-party transactions, discrepancies between documents, and deadlines.

- Keep every figure exactly as written, with its currency and period.
- Name the statement, account, invoice or note a figure comes from.
- "why": what it means for the accounts: a risk, an error to check, or a judgement to make.
- "hook": the question to ask the client or the books.|}
    ~post:("You brief an accountant on one finding from the books. Write 1-3 short paragraphs: the figure or fact first, then what it means for the accounts.\n\n"
           ^ briefing_style ~reader:"an accountant" ~bold:"2-4 key terms")
    ~synthesis:("You connect findings across financial documents for an accountant. Find what they show together: figures that don't reconcile, a trend across periods, or a policy that explains several items. Write 2-4 paragraphs of continuous prose.\n\n"
                ^ briefing_style ~reader:"an accountant" ~bold:"3-6 key terms")

let presets = [ research; litigation; due_diligence; contract_review; accounting ]

let find_preset id = List.find_opt (fun p -> p.id = id) presets

let default = research.initial

let edited t =
  match find_preset t.preset with
  | None -> true
  | Some p -> (t.compile, t.post, t.synthesis) <> (p.initial.compile, p.initial.post, p.initial.synthesis)

let of_row (r : Store.template_row) =
  { version   = r.tr_version
  ; preset    = r.tr_preset
  ; compile   = r.tr_compile
  ; post      = r.tr_post
  ; synthesis = r.tr_synthesis
  }

let current store w =
  Store.current_template store w
  |> Option.fold ~none:default ~some:of_row

let save store w ~by ~preset ~compile ~post ~synthesis =
  let ( let* ) = Result.bind in
  let checked name text =
    let text = String.trim text in
    if text = "" then Error (name ^ " instructions can't be empty")
    else if String.length text > max_chars then Error (Printf.sprintf "%s instructions are over %d characters" name max_chars)
    else Ok text
  in
  let* _ = Option.to_result ~none:("no preset " ^ preset) (find_preset preset) in
  let* compile = checked "Point" compile in
  let* post = checked "Post" post in
  let* synthesis = checked "Synthesis" synthesis in
  let version = Store.insert_template store w ~by ~preset ~compile ~post ~synthesis in
  Ok { version; preset; compile; post; synthesis }
