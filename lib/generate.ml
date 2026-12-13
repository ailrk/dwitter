open Types

(* --- Language detection --- *)

(* The scripts told apart, by codepoint ranges, with the language each
   points to and the share of characters (percent) that decides. *)
let scripts =
  [ ("ja", 1, [ (0x3040, 0x30FF) ])                                           (* kana *)
  ; ("zh", 5, [ (0x4E00, 0x9FFF); (0x3400, 0x4DBF); (0xF900, 0xFAFF) ])   (* CJK ideographs *)
  ; ("ru", 5, [ (0x0400, 0x04FF) ])                                           (* Cyrillic *)
  ; ("ar", 5, [ (0x0600, 0x06FF) ])                                           (* Arabic *)
  ; ("he", 5, [ (0x0590, 0x05FF) ])                                           (* Hebrew *)
  ]

(* Detect the dominant script from the first ~3000 bytes.  Returns an ISO
   639-1 code. *)
let detect_lang text =
  let n = min 3000 (String.length text) in
  let codepoints =
    Util.codepoints (String.sub text 0 n)
    |> Seq.map (fun (_, cp, _) -> cp)
    |> List.of_seq
  in
  let total = List.length codepoints in
  let within ranges cp = List.exists (fun (lo, hi) -> cp >= lo && cp <= hi) ranges in
  let share ranges =
    let count = List.length (List.filter (within ranges) codepoints) in
    if total = 0 then 0 else count * 100 / total
  in
  scripts
  |> List.find_opt (fun (_, threshold, ranges) -> share ranges >= threshold)
  |> Option.fold ~none:"en" ~some:(fun (lang, _, _) -> lang)

let with_lang prompt lang =
  if lang = "English" then prompt
  else prompt ^ "\n\nWrite all text in " ^ lang ^ "."

(* --- Stage 1: compile POIs from document text --- *)

let default_compile_prompt = {|You are a knowledge extractor. Extract 4-6 points of interest from the document.

CRITICAL RULES:
- Every fact must come ONLY from the text inside <document>...</document>.
- Do not use any knowledge from outside that text.
- If you cannot find enough material, return {"pois":[]}.
- NEVER write meta-commentary about the document itself.
  Forbidden: "this document discusses", "the book explores", "the text argues",
  "readers will find", "page X", "chapter X", "the author states".
  Every "fact" must be a direct claim about the world, not about the document.

Output ONLY a JSON object in this exact format:
{"pois":[{"fact":"...","why":"...","hook":"...","tags":["..."]}]}

Fields:
- "fact":  concrete claim about the world drawn from the text (1-2 sentences)
- "why":   why it matters (1-2 sentences)
- "hook":  an engaging question the fact raises (1 sentence)
- "tags":  2-4 lowercase topic tags|}

let max_chars = 12000
let step      = max_chars - max_chars / 10

(* Chunks of at most [max_chars] bytes, each starting [step] bytes after the
   previous one (10% overlap).  Both ends are moved back to the start of a
   UTF-8 character, so no chunk begins or ends inside one; that moves them
   by at most 3 bytes, keeping the number of chunks — and stored chunk
   indices — what the stride gives. *)
let chunk_text s =
  let n = String.length s in
  let rec char_start k =
    if k <= 0 || k >= n then k
    else if Char.code s.[k] land 0xC0 = 0x80 then char_start (k - 1)
    else k
  in
  let chunk_at i =
    let a = char_start i in
    let b = char_start (min n (a + max_chars)) in
    String.sub s a (b - a)
  in
  let rec from i chunks = if i >= n then List.rev chunks else from (i + step) (chunk_at i :: chunks) in
  if n <= max_chars then [ s ] else from 0 []

(* The leading chunks of [s] that end before its end.  Any text that starts
   with [s] has these same chunks at the same indices: both ends of chunk i
   depend only on bytes before i * step + max_chars. *)
let settled_chunks s =
  let n = String.length s in
  List.filteri (fun i _ -> i * step + max_chars < n) (chunk_text s)

(* The string value of [field] in [s], read by hand from a JSON object that
   may not parse (malformed, truncated): escapes decoded; a value cut off by
   the end of the text is taken as far as it goes. *)
let extract_string_field field s =
  let marker = Printf.sprintf {|"%s"|} field in
  let n = String.length s in
  let rec skip_ws i =
    if i < n && (s.[i] = ' ' || s.[i] = '\n' || s.[i] = '\r' || s.[i] = '\t') then skip_ws (i + 1) else i
  in
  (* quoted field name, optional whitespace, colon, optional whitespace,
     opening quote: models often pretty-print with spaces/newlines *)
  let value_start i =
    let colon = skip_ws (i + String.length marker) in
    let quote = skip_ws (colon + 1) in
    if colon < n && s.[colon] = ':' && quote < n && s.[quote] = '"' then Some (quote + 1) else None
  in
  let rec find i =
    if i + String.length marker > n then None
    else if String.sub s i (String.length marker) <> marker then find (i + 1)
    else
      match value_start i with
      | Some start -> Some start
      | None -> find (i + 1)
  in
  let value start =
    let out = Buffer.create 256 in
    let unescape = function
      | 'n' -> '\n'
      | 't' -> '\t'
      | c -> c   (* '"', '\\' and anything else stand for themselves *)
    in
    let rec scan i =
      if i >= n then Buffer.contents out   (* truncated: what there is *)
      else
        match s.[i] with
        | '"' -> Buffer.contents out
        | '\\' when i + 1 < n ->
            Buffer.add_char out (unescape s.[i + 1]);
            scan (i + 2)
        | c ->
            Buffer.add_char out c;
            scan (i + 1)
    in
    scan start
  in
  find 0
  |> Option.map value

(* Reasoning models may prefix replies with <think>…</think> (braces in the
   reasoning would otherwise confuse [extract_json]); drop everything up to the
   last closing tag. *)
let strip_think s =
  let close = "</think>" in
  let n = String.length s in
  let m = String.length close in
  let rec last_close i = if i < 0 then None else if String.sub s i m = close then Some (i + m) else last_close (i - 1) in
  match last_close (n - m) with
  | None -> s
  | Some after -> String.trim (String.sub s after (n - after))

let strip_code_fence s =
  let drop_prefix prefix s =
    if String.starts_with ~prefix s then String.trim (String.sub s (String.length prefix) (String.length s - String.length prefix))
    else s
  in
  let drop_suffix suffix s =
    if String.ends_with ~suffix s then String.trim (String.sub s 0 (String.length s - String.length suffix))
    else s
  in
  String.trim s
  |> drop_prefix "```json"
  |> drop_prefix "```"
  |> drop_suffix "```"

(* Returns true if the text shows obvious repetition — a sign the LLM looped:
   more than a third of its segments (lines, and sentences within them) are
   duplicates.  Sentences end at . ! ? before whitespace, or at the
   full-width 。！？ — so a loop is caught whatever the language, and in
   repeated diagram code too, which has no sentences at all. *)
(* The text's segments: lines, and sentences within them, lowercased; only
   those over 20 characters. *)
let segments text =
  let n = String.length text in
  let current = Buffer.create 80 in
  let found = ref [] in
  let flush () =
    let segment = String.trim (Buffer.contents current) in
    if String.length segment > 20 then found := String.lowercase_ascii segment :: !found;
    Buffer.clear current
  in
  let full_width_end i = List.find_opt (fun p -> Util.starts_at text i p) [ "\u{3002}"; "\u{FF01}"; "\u{FF1F}" ] in   (* 。！？ *)
  let sentence_end i c = (c = '.' || c = '!' || c = '?') && (i + 1 = n || text.[i + 1] = ' ') in
  let rec go i =
    if i < n then
      match full_width_end i, text.[i] with
      | Some mark, _ ->
          Buffer.add_string current mark;
          flush ();
          go (i + String.length mark)
      | None, '\n' ->
          flush ();
          go (i + 1)
      | None, c ->
          Buffer.add_char current c;
          if sentence_end i c then flush ();
          go (i + 1)
  in
  go 0;
  flush ();
  List.rev !found

(* Returns true if the text shows obvious repetition — a sign the LLM looped:
   more than a third of its segments (lines, and sentences within them) are
   duplicates.  Sentences end at . ! ? before whitespace, or at the
   full-width 。！？ — so a loop is caught whatever the language, and in
   repeated diagram code too, which has no sentences at all. *)
let is_repetitive text =
  let duplicates segments =
    let seen = Hashtbl.create 16 in
    let is_duplicate segment =
      let dup = Hashtbl.mem seen segment in
      Hashtbl.replace seen segment ();
      dup
    in
    List.length (List.filter is_duplicate segments)
  in
  if String.length text < 100 then false
  else
    let all = segments text in
    let total = List.length all in
    total >= 3 && duplicates all * 3 > total

(* Slice the first JSON object out of [text]: from the first '{' to its
   matching '}', skipping braces inside strings, so trailing junk (a stray
   '}', commentary) is dropped.  If the text ends before the object closes
   (truncated output), cut back to the last fully closed nested object/array
   and append the missing closers — complete elements are salvaged, the
   partial tail is lost. *)
let extract_json text =
  let text = strip_code_fence text in
  match String.index_opt text '{' with
  | None -> text
  | Some start ->
    let n = String.length text in
    let closers stack = String.concat "" (List.map (String.make 1) stack) in
    (* stack: expected closers, innermost first.
       cut: (end offset, stack) just after the last closed nested container. *)
    let rec scan i stack in_str esc cut =
      if i >= n then
        match cut with
        | Some (pos, stk) -> String.sub text start (pos - start) ^ closers stk
        | None            -> String.sub text start (n - start)
      else
        let c = text.[i] in
        if in_str then
          if esc            then scan (i + 1) stack true false cut
          else if c = '\\'  then scan (i + 1) stack true true  cut
          else if c = '"'   then scan (i + 1) stack false false cut
          else                   scan (i + 1) stack true false cut
        else
          match c with
          | '"' -> scan (i + 1) stack true false cut
          | '{' -> scan (i + 1) ('}' :: stack) false false cut
          | '[' -> scan (i + 1) (']' :: stack) false false cut
          | '}' | ']' ->
            (match stack with
             | [] | [_] -> String.sub text start (i - start + 1)
             | _ :: rest -> scan (i + 1) rest false false (Some (i + 1, rest)))
          | _ -> scan (i + 1) stack false false cut
    in
    scan start [] false false None

(* The answer in a reply: the *last* JSON object that parses and has field
   [key].  This does not depend on how a model marks up its reasoning
   (<think> tags or nothing at all): the answer comes after the reasoning,
   and drafts or examples inside the reasoning either lack [key] or come
   earlier.  Falls back to [extract_json] — first object, with truncation
   salvage — when no complete candidate qualifies. *)
let extract_json_for ~key text =
  let text = strip_code_fence text in
  let n = String.length text in
  let has_key candidate =
    match Yojson.Basic.from_string candidate with
    | `Assoc fields -> List.mem_assoc key fields
    | _ -> false
    | exception _ -> false
  in
  let rec scan i best =
    match String.index_from_opt text i '{' with
    | None -> best
    | Some j ->
        let candidate = extract_json (String.sub text j (n - j)) in
        scan (j + 1) (if has_key candidate then Some candidate else best)
  in
  match scan 0 None with
  | Some answer -> answer
  | None -> extract_json text

(* Detect meta-commentary: POIs that describe the document rather than the world. *)
let meta_patterns =
  [ "this document"; "this book"; "this text"; "this paper"; "this article"
  ; "this chapter"; "this section"; "the document"; "the book discusses"
  ; "the text discusses"; "the author"; "the writer"; "readers will"
  ; "readers can"; "readers seeking"; "this study"; "the study examines"
  ; "the paper"; "the work explores"; "this work"; "on page"; "on pages"
  ; "in chapter"
  ]

let is_meta_commentary s =
  let lower = String.lowercase_ascii s in
  List.exists (Util.contains lower) meta_patterns

(* Ok [] = well-formed response with no usable POIs; Error = unparseable. *)
let parse_pois text =
  let open Yojson.Basic.Util in
  let poi_of item =
    let field name = item |> member name |> to_string in
    let fact = field "fact" in
    let why = field "why" in
    if is_meta_commentary fact || is_meta_commentary why then None
    else Some { fact; why; hook = field "hook"; tags = item |> member "tags" |> to_list |> List.map to_string }
  in
  let usable item = try poi_of item with _ -> None in
  match extract_json_for ~key:"pois" text |> Yojson.Basic.from_string |> member "pois" |> to_list with
  | exception exn ->
      Error (Printf.sprintf "unparseable POI response (%s): %s" (Printexc.to_string exn) (Util.clip 203 (String.trim text)))
  | items ->
      Ok (List.filter_map usable items)

let norm s = String.lowercase_ascii (String.trim s)

(* The same POI, near enough: their first 60 characters agree. *)
let similar a b =
  let a = norm a in
  let b = norm b in
  let prefix = min 60 (min (String.length a) (String.length b)) in
  a <> "" && b <> "" && String.sub a 0 prefix = String.sub b 0 prefix

let merge_pois (a : poi) (b : poi) : poi =
  let longer x y = if String.length x >= String.length y then x else y in
  let union xs ys = List.sort_uniq compare (xs @ ys) in
  { fact = longer a.fact b.fact
  ; why  = longer a.why b.why
  ; hook = longer a.hook b.hook
  ; tags = union a.tags b.tags
  }

(* One streamed JSON chat with [backend].  In verbose (debug) mode the
   prompt, the user message and the reply are printed under [stage].
   Returns the reply with any reasoning block dropped. *)
(* [whole]: a reply the server cut off at its output limit is an error
   (a post must be complete); otherwise what arrived is used (compile
   salvages the POIs of a cut-off reply). *)
let chat ~env ~cfg ~(backend : llm_backend) ~stage ~temperature ~whole ~system user =
  let dim label = Printf.sprintf "\027[2m[%s] %s\027[0m" stage label in
  let on_token = if cfg.verbose then fun s -> print_string s; flush stdout else ignore in
  if cfg.verbose then begin
    Printf.printf "\n%s\n%s\n" (dim "system prompt:") system;
    Printf.printf "\n%s\n%s\n%!" (dim (Printf.sprintf "user message (%d chars):" (String.length user))) (Util.elide user 800)
  end;
  let reply =
    Llm.chat_json ~env (Llm.endpoint cfg backend) ?reasoning_effort:backend.reasoning_effort
      ~model:backend.model ~temperature ~verbose:cfg.verbose ~on_token
      [ ("system", system); ("user", user) ]
  in
  match reply with
  | Error e ->
      Error ("LLM: " ^ e)
  | Ok { cut_off = true; text } when whole ->
      Error (Printf.sprintf "LLM: reply cut off at the server's output limit after %d characters" (String.length text))
  | Ok { text; _ } ->
      if cfg.verbose then Printf.printf "\n%s\n%s\n%!" (dim "raw response:") text;
      Ok (strip_think text)

(* A post the model wrote — (content, tags, diagram) — for dweets and
   syntheses alike.  Read from the reply's JSON object; when that doesn't
   parse (malformed, truncated), from a reply that is just prose, or from the
   "content" and "diagram" fields scanned by hand.  [min_chars]: the shortest
   content those fallbacks accept.  A mermaid block left inside the content
   moves to the diagram, and the diagram is cleaned (None if not worth
   showing). *)
let parse_post ~min_chars reply =
  let open Yojson.Basic.Util in
  let long_enough n text = String.length (String.trim text) >= n in
  let from_json () =
    match Yojson.Basic.from_string (extract_json_for ~key:"content" reply) with
    | exception _ -> None
    | json ->
        (match json |> member "content" with
         | `String content ->
             let tags = try json |> member "tags" |> to_list |> List.map to_string with _ -> [] in
             let diagram =
               match json |> member "diagram" with
               | `String d when String.trim d <> "" -> Some d
               | _ -> None
             in
             Some (content, tags, diagram)
         | _ -> None)
  in
  let from_prose () =
    let prose = String.trim (strip_code_fence reply) in
    if String.length prose >= max 100 min_chars && prose.[0] <> '{' then Some (prose, [], None) else None
  in
  let from_fields () =
    let diagram =
      match extract_string_field "diagram" reply with
      | Some d when long_enough 11 d -> Some (String.trim d)
      | _ -> None
    in
    match extract_string_field "content" reply with
    | Some content when long_enough min_chars content -> Some (content, [], diagram)
    | _ -> None
  in
  let first_of attempts = List.find_map (fun attempt -> attempt ()) attempts in
  let checked (content, tags, diagram) =
    let content, embedded = Diagram.split_out content in
    let content = String.trim content in
    let diagram = if diagram <> None then diagram else embedded in
    if content = "" then Error "empty content"
    else if is_repetitive content then Error "repetition loop detected"
    else Ok (content, tags, Option.bind diagram Diagram.clean)
  in
  match first_of [ from_json; from_prose; from_fields ] with
  | None -> Error (Printf.sprintf "unparseable reply: %s" (Util.utf8_prefix (String.trim reply) 300))
  | Some post -> checked post

let compile_chunk ~env ~cfg ~backend ~corrections ~lang chunk =
  let corrections_section =
    if corrections = [] then ""
    else
      corrections
      |> List.map (fun c -> "- " ^ c)
      |> String.concat "\n"
      |> ( ^ ) "\n\nPrior corrections for this section:\n"
  in
  let user = "<document>\n" ^ chunk ^ "\n</document>" ^ corrections_section in
  chat ~env ~cfg ~backend ~stage:"compile" ~temperature:0.0 ~whole:false ~system:(with_lang cfg.compile_prompt lang) user
  |> Fun.flip Result.bind parse_pois

(* --- Stage 2: generate dweet from a single POI --- *)

let default_dweet_prompt = {|You explain ideas clearly to smart people who are busy.

Write a post about the given idea. Usually 3-5 paragraphs; go longer only when the idea genuinely demands more depth. Never pad.

Rules:
- Stay grounded in the Fact given. Do not introduce external examples, analogies, or claims that are not in the source material.
- Short sentences. One idea per sentence.
- No throat-clearing. Start with the idea, not a setup.
- No filler: cut "it is worth noting", "this is significant because", "in other words", "fundamentally", "essentially", "it's important to understand".
- No passive voice if you can avoid it.
- Concrete over abstract. If there's a number, a name, or an example in the Fact — use it.
- Write like you're explaining to a friend, not writing an essay.
- Bold exactly 3–5 key terms using **double asterisks**. Pick the nouns, names, or technical terms that carry the most meaning. Do not bold verbs, adjectives, or connectives.

Diagram (optional): only include if the structure is genuinely invisible in prose — a causal chain, a hierarchy, a decision branch. Good fits: flowchart LR (process/causality), graph LR (relationships). Bad fits: a diagram that just re-lists the paragraph's nouns, or one that could be replaced by a single sentence.
Rules for diagrams:
- 3–5 nodes maximum. If you need more, the diagram is too broad — cut.
- Node labels: 1–3 words, no filler. "Compiler" not "The Compiler Stage".
- Edge labels only if the relationship is not obvious from node names alone.
- Syntax: the first line is "flowchart LR". Every node is a short id plus a quoted label, e.g. A["Interest rates"]; after that, refer to it by its id alone. Quote edge labels too: A -->|"raise"| B["Borrowing costs"]. Quotes let labels contain parentheses, colons and symbols safely.
- Every node must be connected by an arrow (-->). Boxes without arrows are not a diagram.
- Omit "diagram" entirely rather than produce a mediocre one.

CRITICAL: Do NOT embed mermaid code inside the "content" string. The diagram goes ONLY in the separate "diagram" field. The "content" field must be plain prose only.
Math: use \(...\) for inline math and \[...\] for display math. Never use $...$ (it conflicts with currency symbols).

Output ONLY a JSON object, without diagram:
{"content":"...","tags":["..."]}
or with a diagram (newlines escaped as \n; replace every ... with real content):
{"content":"...","tags":["..."],"diagram":"flowchart LR\n    A[\"...\"] --> B[\"...\"]\n    B --> C[\"...\"]"}|}

let generate_dweet ~env ~cfg ~backend ~source_doc ~lang (p : poi) =
  let user =
    Printf.sprintf "Fact: %s\nWhy it matters: %s\nAngle: %s\nTags: %s" p.fact p.why p.hook (String.concat ", " p.tags)
  in
  let dweet (content, tags, diagram) =
    { Types.id = 0
    ; content
    ; tags
    ; source_doc
    ; created_at = Unix.gettimeofday ()
    ; diagram
    ; doc_position = None
    }
  in
  chat ~env ~cfg ~backend ~stage:"generate" ~temperature:0.6 ~whole:true ~system:(with_lang cfg.dweet_prompt lang) user
  |> Fun.flip Result.bind (parse_post ~min_chars:20)
  |> Result.map dweet

(* --- Stage 3: synthesize across multiple POIs --- *)

let default_synthesize_prompt = {|You connect ideas across different sources.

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
- Bold exactly 5-10 key terms using **double asterisks**. Pick the nouns, names, or technical terms most central to the synthesis. Do not bold verbs, adjectives, or connectives.

Diagram (optional): only include if the cross-document structure is genuinely invisible in prose — a shared mechanism, a causal chain, a hierarchy that spans both sources. Good fits: flowchart LR (process/causality), graph LR (relationships).
Rules for diagrams:
- 3–5 nodes maximum. Cut ruthlessly — one tight diagram beats a sprawling one.
- Node labels: 1–3 words. No filler.
- Edge labels only when the relationship is not obvious.
- Syntax: the first line is "flowchart LR". Every node is a short id plus a quoted label, e.g. A["Interest rates"]; after that, refer to it by its id alone. Quote edge labels too: A -->|"raise"| B["Borrowing costs"]. Quotes let labels contain parentheses, colons and symbols safely.
- Every node must be connected by an arrow (-->). Boxes without arrows are not a diagram.
- Omit "diagram" entirely rather than produce a decorative one.

CRITICAL: Do NOT embed mermaid code inside the "content" string. The diagram goes ONLY in the separate "diagram" field. The "content" field must be plain prose only.
Math: use \(...\) for inline math and \[...\] for display math. Never use $...$ (it conflicts with currency symbols).

Output ONLY a JSON object:
{"content":"...","tags":["..."]}
or with a diagram (newlines escaped as \n; replace every ... with real content):
{"content":"...","tags":["..."],"diagram":"flowchart LR\n    A[\"...\"] --> B[\"...\"]"}|}

(* [sources]: (POI, the chunk it came from, its doc's name). *)
let generate_synthesis ~env ~cfg ~backend ~lang (sources : (poi * string * string) list) =
  let source_text i ((p : poi), chunk, doc_name) =
    let passage = Util.clip 1500 chunk in
    Printf.sprintf "[Source %d — %s]\nFact: %s\nWhy it matters: %s\nPassage:\"\"\"\n%s\n\"\"\""
      (i + 1) (Filename.remove_extension doc_name) p.fact p.why passage
  in
  let user = sources |> List.mapi source_text |> String.concat "\n\n" in
  let synthesis (content, tags, diagram) =
    { Types.id = 0
    ; content
    ; tags
    ; source_pois = []
    ; source_docs = []
    ; created_at = Unix.gettimeofday ()
    ; diagram
    }
  in
  chat ~env ~cfg ~backend ~stage:"synthesize" ~temperature:0.3 ~whole:true ~system:(with_lang cfg.synthesize_prompt lang) user
  |> Fun.flip Result.bind (parse_post ~min_chars:50)
  |> Result.map synthesis
