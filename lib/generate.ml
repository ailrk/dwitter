open Types

(* --- Language detection --- *)

let utf8_next s i =
  let n  = String.length s in
  let b0 = Char.code s.[i] in
  if b0 land 0x80 = 0 then (b0, 1)
  else if b0 land 0xE0 = 0xC0 && i+1 < n then
    ((b0 land 0x1F) lsl 6 lor (Char.code s.[i+1] land 0x3F), 2)
  else if b0 land 0xF0 = 0xE0 && i+2 < n then
    ((b0 land 0x0F) lsl 12 lor (Char.code s.[i+1] land 0x3F) lsl 6
     lor (Char.code s.[i+2] land 0x3F), 3)
  else if b0 land 0xF8 = 0xF0 && i+3 < n then
    ((b0 land 0x07) lsl 18 lor (Char.code s.[i+1] land 0x3F) lsl 12
     lor (Char.code s.[i+2] land 0x3F) lsl 6 lor (Char.code s.[i+3] land 0x3F), 4)
  else (b0, 1)

(* Detect dominant script from first ~3000 bytes. Returns an ISO 639-1 code. *)
let detect_lang text =
  let n     = min 3000 (String.length text) in
  let cjk   = ref 0 in
  let kana  = ref 0 in
  let cyr   = ref 0 in
  let arab  = ref 0 in
  let hebr  = ref 0 in
  let total = ref 0 in
  let i     = ref 0 in
  while !i < n do
    let (cp, bytes) = utf8_next text !i in
    i := !i + bytes;
    incr total;
    if   (cp >= 0x4E00 && cp <= 0x9FFF)
      || (cp >= 0x3400 && cp <= 0x4DBF)
      || (cp >= 0xF900 && cp <= 0xFAFF)
    then incr cjk
    else if (cp >= 0x3040 && cp <= 0x30FF) then incr kana
    else if (cp >= 0x0400 && cp <= 0x04FF) then incr cyr
    else if (cp >= 0x0600 && cp <= 0x06FF) then incr arab
    else if (cp >= 0x0590 && cp <= 0x05FF) then incr hebr
  done;
  let pct x = if !total = 0 then 0 else x * 100 / !total in
  if   pct !kana >= 1 then "ja"
  else if pct !cjk >= 5 then "zh"
  else if pct !cyr >= 5 then "ru"
  else if pct !arab >= 5 then "ar"
  else if pct !hebr >= 5 then "he"
  else "en"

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

let chunk_text s =
  let n = String.length s in
  if n <= max_chars then [s]
  else
    let step = max_chars - (max_chars / 10) in (* 10% char overlap *)
    let rec loop i acc =
      if i >= n then List.rev acc
      else
        let len = min max_chars (n - i) in
        loop (i + step) (String.sub s i len :: acc)
    in
    loop 0 []

let extract_string_field field s =
  let marker = Printf.sprintf {|"%s"|} field in
  let mlen   = String.length marker in
  let slen   = String.length s in
  let rec skip_ws i =
    if i < slen && (s.[i] = ' ' || s.[i] = '\n' || s.[i] = '\r' || s.[i] = '\t')
    then skip_ws (i + 1) else i
  in
  (* quoted field name, optional whitespace, colon, optional whitespace,
     opening quote: models often pretty-print with spaces/newlines *)
  let rec find i =
    if i + mlen > slen then None
    else if String.sub s i mlen = marker then
      let j = skip_ws (i + mlen) in
      if j < slen && s.[j] = ':' then
        let k = skip_ws (j + 1) in
        if k < slen && s.[k] = '"' then Some (k + 1) else find (i + 1)
      else find (i + 1)
    else find (i + 1)
  in
  match find 0 with
  | None -> None
  | Some start ->
    let buf = Buffer.create 256 in
    let rec scan i =
      if i >= slen then Some (Buffer.contents buf)  (* truncated — take what we have *)
      else match s.[i] with
      | '"'                    -> Some (Buffer.contents buf)
      | '\\' when i + 1 < slen ->
        (match s.[i + 1] with
        | 'n'  -> Buffer.add_char buf '\n'; scan (i + 2)
        | 't'  -> Buffer.add_char buf '\t'; scan (i + 2)
        | '"'  -> Buffer.add_char buf '"';  scan (i + 2)
        | '\\' -> Buffer.add_char buf '\\'; scan (i + 2)
        | c    -> Buffer.add_char buf c;    scan (i + 2))
      | c -> Buffer.add_char buf c; scan (i + 1)
    in
    scan start

(* Strip qwen3 <think>...</think> blocks in case they leak through /no_think *)
(* Reasoning models may prefix replies with <think>…</think> (braces in the
   reasoning would otherwise confuse [extract_json]); drop everything up to the
   last closing tag. *)
let strip_think s =
  let close = "</think>" in
  let clen  = String.length close in
  let slen  = String.length s in
  let last  = ref (-1) in
  for i = 0 to slen - clen do
    if String.sub s i clen = close then last := i + clen
  done;
  if !last < 0 then s
  else String.trim (String.sub s !last (slen - !last))

let strip_code_fence s =
  let s = String.trim s in
  let drop_prefix pfx s =
    let n = String.length pfx in
    if String.length s >= n && String.sub s 0 n = pfx
    then String.trim (String.sub s n (String.length s - n))
    else s
  in
  let drop_suffix sfx s =
    let n = String.length sfx in
    if String.length s >= n && String.sub s (String.length s - n) n = sfx
    then String.trim (String.sub s 0 (String.length s - n))
    else s
  in
  s |> drop_prefix "```json" |> drop_prefix "```" |> drop_suffix "```"

(* If the LLM embeds a ```mermaid...``` block inside the content string,
   extract it into the diagram field and strip it from content. *)
let extract_mermaid_from_content content =
  let open_tag  = "```mermaid" in
  let close_tag = "```" in
  let otlen = String.length open_tag in
  let ctlen = String.length close_tag in
  let slen  = String.length content in
  let sub_eq s i tag len =
    i + len <= s && String.sub content i len = tag
  in
  let rec find_open i =
    if i + otlen > slen then None
    else if sub_eq slen i open_tag otlen then Some i
    else find_open (i + 1)
  in
  match find_open 0 with
  | None -> (content, None)
  | Some open_pos ->
    let j = ref (open_pos + otlen) in
    while !j < slen && (content.[!j] = ' ' || content.[!j] = '\r' || content.[!j] = '\n') do incr j done;
    let code_start = !j in
    let rec find_close i =
      if i + ctlen > slen then slen
      else if sub_eq slen i close_tag ctlen then i
      else find_close (i + 1)
    in
    let close_pos = find_close code_start in
    let mermaid_code = String.trim (String.sub content code_start (close_pos - code_start)) in
    let close_end = if close_pos < slen then close_pos + ctlen else slen in
    let before = String.trim (String.sub content 0 open_pos) in
    let after  = String.trim (String.sub content close_end (slen - close_end)) in
    let clean  = match before, after with
      | "", "" -> ""
      | b,  "" -> b
      | "",  a -> a
      | b,   a -> b ^ "\n\n" ^ a
    in
    (clean, if mermaid_code = "" then None else Some mermaid_code)

(* Returns true if the text shows obvious repetition — a sign the LLM looped.
   Splits into sentences and flags if any sentence appears more than once. *)
let is_repetitive text =
  let slen = String.length text in
  if slen < 100 then false
  else begin
    (* Split on ". " or ".\n" to get sentences *)
    let sentences = ref [] in
    let buf = Buffer.create 80 in
    let flush () =
      let s = String.trim (Buffer.contents buf) in
      if String.length s > 20 then sentences := s :: !sentences;
      Buffer.clear buf
    in
    for i = 0 to slen - 1 do
      let c = text.[i] in
      if c = '.' && i + 1 < slen
         && (text.[i+1] = ' ' || text.[i+1] = '\n')
      then (Buffer.add_char buf c; flush ())
      else Buffer.add_char buf c
    done;
    flush ();
    let ss = !sentences in
    let n  = List.length ss in
    if n < 3 then false
    else begin
      let seen = Hashtbl.create 16 in
      let dups = ref 0 in
      List.iter (fun s ->
        let k = String.lowercase_ascii (String.trim s) in
        if Hashtbl.mem seen k then incr dups
        else Hashtbl.add seen k ()
      ) ss;
      (* Flag if more than a third of sentences are duplicates *)
      !dups * 3 > n
    end
  end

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
  let has_key s =
    match Yojson.Basic.from_string s with
    | `Assoc fields -> List.mem_assoc key fields
    | _ -> false
    | exception _ -> false
  in
  let rec scan i best =
    match String.index_from_opt text i '{' with
    | None -> best
    | Some j ->
      let cand = extract_json (String.sub text j (n - j)) in
      scan (j + 1) (if has_key cand then Some cand else best)
  in
  match scan 0 None with
  | Some s -> s
  | None   -> extract_json text

(* Detect meta-commentary: POIs that describe the document rather than the world. *)
let meta_patterns = [
  "this document"; "this book"; "this text"; "this paper"; "this article";
  "this chapter"; "this section"; "the document"; "the book discusses";
  "the text discusses"; "the author"; "the writer"; "readers will";
  "readers can"; "readers seeking"; "this study"; "the study examines";
  "the paper"; "the work explores"; "this work"; "on page"; "on pages";
  "in chapter";
]

let is_meta_commentary s =
  let lc = String.lowercase_ascii s in
  List.exists (fun pat -> (* check if pat is a substring of lc *)
    let plen = String.length pat in
    let slen = String.length lc in
    let found = ref false in
    for i = 0 to slen - plen do
      if not !found && String.sub lc i plen = pat then found := true
    done;
    !found
  ) meta_patterns

(* Ok [] = well-formed response with no usable POIs; Error = unparseable. *)
let parse_pois text =
  let open Yojson.Basic.Util in
  match Yojson.Basic.from_string (extract_json_for ~key:"pois" text) |> member "pois" |> to_list with
  | exception exn ->
    let raw = String.trim text in
    let raw = if String.length raw > 200 then String.sub raw 0 200 ^ "..." else raw in
    Error (Printf.sprintf "unparseable POI response (%s): %s" (Printexc.to_string exn) raw)
  | items ->
    Ok (items
    |> List.filter_map (fun item ->
      try
        let fact = item |> member "fact" |> to_string in
        let why  = item |> member "why"  |> to_string in
        if is_meta_commentary fact || is_meta_commentary why then None
        else Some {
          fact;
          why;
          hook = item |> member "hook" |> to_string;
          tags = item |> member "tags" |> to_list |> List.map to_string;
        }
      with _ -> None))

let norm s =
  String.lowercase_ascii (String.trim s)

let similar a b =
  let na = norm a and nb = norm b in
  let la = String.length na and lb = String.length nb in
  if la = 0 || lb = 0 then false
  else
    let prefix = min la lb |> min 60 in
    String.sub na 0 prefix = String.sub nb 0 prefix

let merge_pois (a : poi) (b : poi) : poi =
  let longer x y = if String.length x >= String.length y then x else y in
  let union_tags xs ys =
    let seen = Hashtbl.create 8 in
    List.iter (fun t -> Hashtbl.replace seen t ()) xs;
    List.iter (fun t -> Hashtbl.replace seen t ()) ys;
    Hashtbl.fold (fun t () acc -> t :: acc) seen []
  in
  { fact = longer a.fact b.fact
  ; why  = longer a.why  b.why
  ; hook = longer a.hook b.hook
  ; tags = union_tags a.tags b.tags
  }

let preview s max =
  let n = String.length s in
  if n <= max then s
  else String.sub s 0 (max - 30)
       ^ Printf.sprintf "\n  ...[%d chars]...\n  " (n - max)
       ^ String.sub s (n - 27) 27

let compile_chunk ~env ~cfg ~corrections ~lang chunk =
  let prompt  = with_lang cfg.compile_prompt lang in
  let corr_section =
    if corrections = [] then ""
    else "\n\nPrior corrections for this section:\n"
         ^ String.concat "\n" (List.map (fun c -> "- " ^ c) corrections)
  in
  let user_msg = "<document>\n" ^ chunk ^ "\n</document>" ^ corr_section in
  if cfg.verbose then begin
    Printf.printf "\n\027[2m[compile] system prompt:\027[0m\n%s\n" prompt;
    Printf.printf "\n\027[2m[compile] user message (%d chars):\027[0m\n%s\n%!"
      (String.length user_msg) (preview user_msg 600)
  end;
  let on_token = if cfg.verbose
    then (fun s -> print_string s; flush stdout)
    else (fun _ -> ())
  in
  let messages = [("system", prompt); ("user", user_msg)] in
  match Llm.chat_json ~env (Llm.of_config cfg)
          ~model:cfg.llm_model ~temperature:0.0 ~verbose:cfg.verbose ~on_token messages with
  | Error e -> Error (Printf.sprintf "LLM: %s" e)
  | Ok response ->
    if cfg.verbose then
      Printf.printf "\n\027[2m[compile] raw response:\027[0m\n%s\n%!" response;
    parse_pois (strip_think response)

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
- Omit "diagram" entirely rather than produce a mediocre one.

CRITICAL: Do NOT embed mermaid code inside the "content" string. The diagram goes ONLY in the separate "diagram" field. The "content" field must be plain prose only.
Math: use \(...\) for inline math and \[...\] for display math. Never use $...$ (it conflicts with currency symbols).

Output ONLY a JSON object in this exact format (with diagram):
{"content":"...","tags":["..."],"diagram":"flowchart LR\n    A --> B\n    B --> C"}
or without diagram:
{"content":"...","tags":["..."]}|}

let generate_dweet ~env ~cfg ~source_doc ~lang (p : poi) =
  let prompt  = with_lang cfg.dweet_prompt lang in
  let user_msg = Printf.sprintf
    "Fact: %s\nWhy it matters: %s\nAngle: %s\nTags: %s"
    p.fact p.why p.hook (String.concat ", " p.tags)
  in
  if cfg.verbose then begin
    Printf.printf "\n\027[2m[generate] system prompt:\027[0m\n%s\n" prompt;
    Printf.printf "\n\027[2m[generate] user message:\027[0m\n%s\n%!" user_msg
  end;
  let on_token = if cfg.verbose
    then (fun s -> print_string s; flush stdout)
    else (fun _ -> ())
  in
  let messages = [("system", prompt); ("user", user_msg)] in
  match Llm.chat_json ~env (Llm.of_config cfg)
          ~model:cfg.llm_model ~temperature:0.6 ~verbose:cfg.verbose ~on_token messages with
  | Error e -> Error (Printf.sprintf "LLM: %s" e)
  | Ok response ->
    if cfg.verbose then
      Printf.printf "\n\027[2m[generate] raw response:\027[0m\n%s\n%!" response;
    let open Yojson.Basic.Util in
    (try
      let json    = Yojson.Basic.from_string (extract_json_for ~key:"content" (strip_think response)) in
      let content = json |> member "content" |> to_string in
      if is_repetitive content then Error "repetition loop detected"
      else begin
        let tags    = json |> member "tags" |> to_list |> List.map to_string in
        let diagram0 = match json |> member "diagram" with
          | `String s when String.length (String.trim s) > 0 -> Some s
          | _ -> None
        in
        let (content, diagram) =
          let (c, d) = extract_mermaid_from_content content in
          (c, match diagram0 with Some _ -> diagram0 | None -> d)
        in
        Ok { id = 0; content; tags; source_doc; created_at = Unix.gettimeofday (); diagram; doc_position = None }
      end
    with _ ->
      let clean = strip_think response in
      match extract_string_field "content" clean with
      | Some content when String.length (String.trim content) >= 20 ->
        if is_repetitive content then Error "repetition loop detected"
        else begin
          let diagram =
            match extract_string_field "diagram" clean with
            | Some d when String.length (String.trim d) > 10 -> Some (String.trim d)
            | _ -> None
          in
          Ok { id = 0; content = String.trim content; tags = []; source_doc;
               created_at = Unix.gettimeofday (); diagram; doc_position = None }
        end
      | _ ->
        let raw = if String.length clean > 200 then String.sub clean 0 200 ^ "..." else clean in
        Error (Printf.sprintf "unparseable dweet response: %s" raw))

(* --- Embedding utilities --- *)

let floats_to_json fs =
  "[" ^ String.concat "," (List.map (Printf.sprintf "%.6g") fs) ^ "]"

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
- Omit "diagram" entirely rather than produce a decorative one.

CRITICAL: Do NOT embed mermaid code inside the "content" string. The diagram goes ONLY in the separate "diagram" field. The "content" field must be plain prose only.
Math: use \(...\) for inline math and \[...\] for display math. Never use $...$ (it conflicts with currency symbols).

Output ONLY a JSON object:
{"content":"...","tags":["..."]}
or with diagram:
{"content":"...","tags":["..."],"diagram":"flowchart LR\n    A --> B"}|}

let generate_synthesis ~env ~cfg ~lang (sources : (poi * string * string) list) =
  let prompt = with_lang cfg.synthesize_prompt lang in
  let user_msg = sources |> List.mapi (fun i (p, chunk, doc_name) ->
    let name   = Filename.remove_extension doc_name in
    let passage = if String.length chunk > 1500
                  then String.sub chunk 0 1497 ^ "..."
                  else chunk in
    Printf.sprintf "[Source %d — %s]\nFact: %s\nWhy it matters: %s\nPassage:\"\"\"\n%s\n\"\"\""
      (i + 1) name p.fact p.why passage
  ) |> String.concat "\n\n" in
  if cfg.verbose then begin
    Printf.printf "\n\027[2m[synthesize] system prompt:\027[0m\n%s\n" prompt;
    Printf.printf "\n\027[2m[synthesize] user message (%d chars):\027[0m\n%s\n%!"
      (String.length user_msg) (preview user_msg 800)
  end;
  let on_token = if cfg.verbose
    then (fun s -> print_string s; flush stdout)
    else (fun _ -> ())
  in
  let messages = [("system", prompt); ("user", user_msg)] in
  match Llm.chat_json ~env (Llm.of_config cfg)
          ~model:cfg.llm_model ~temperature:0.3 ~verbose:cfg.verbose ~on_token messages with
  | Error e -> Error (Printf.sprintf "LLM: %s" e)
  | Ok response ->
    if cfg.verbose then
      Printf.printf "\n\027[2m[synthesize] raw response:\027[0m\n%s\n%!" response;
    let clean = strip_think response in
    let open Yojson.Basic.Util in
    (try
      let json    = Yojson.Basic.from_string (extract_json_for ~key:"content" clean) in
      let content = json |> member "content" |> to_string in
      if String.length (String.trim content) = 0 then
        Error "empty content field"
      else if is_repetitive content then
        Error "repetition loop detected"
      else
        let tags = (try json |> member "tags" |> to_list |> List.map to_string with _ -> []) in
        let diagram0 = (try match json |> member "diagram" with
          | `String s when String.length (String.trim s) > 0 -> Some s
          | _ -> None
          with _ -> None) in
        let (content, diagram) =
          let (c, d) = extract_mermaid_from_content content in
          (c, match diagram0 with Some _ -> diagram0 | None -> d)
        in
        Ok { Types.id = 0; content; tags; source_pois = []; source_docs = []; created_at = Unix.gettimeofday (); diagram }
    with _ ->
      let prose = String.trim (strip_code_fence clean) in
      if String.length prose >= 100 && prose.[0] <> '{' then
        if is_repetitive prose then Error "repetition loop detected"
        else
          let (content, diagram) = extract_mermaid_from_content prose in
          Ok { Types.id = 0; content; tags = []; source_pois = []; source_docs = []; created_at = Unix.gettimeofday (); diagram }
      else
        match extract_string_field "content" clean with
        | Some content when String.length (String.trim content) >= 50 ->
          if is_repetitive content then Error "repetition loop detected"
          else begin
            let diagram0 =
              match extract_string_field "diagram" clean with
              | Some d when String.length (String.trim d) > 10 -> Some (String.trim d)
              | _ -> None
            in
            let (content, diagram) =
              let (c, d) = extract_mermaid_from_content (String.trim content) in
              (c, match diagram0 with Some _ -> diagram0 | None -> d)
            in
            Ok { Types.id = 0; content; tags = []; source_pois = []; source_docs = []; created_at = Unix.gettimeofday (); diagram }
          end
        | _ ->
          let raw = if String.length clean > 300 then String.sub clean 0 300 else clean in
          Error (Printf.sprintf "parse failed | %s" raw))
