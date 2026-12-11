(* The mermaid diagram of a post the model wrote: taken out of the post's
   text when the model put it there ([split_out]), and repaired so it
   renders, or dropped when not worth showing ([clean]).  Plain string work:
   nothing here talks to the model. *)

(* The first ```mermaid...``` block in [content]: (content without it, its
   code if not empty); None when there is no block. *)
let extract_one_mermaid content =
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
  | None -> None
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
    Some (clean, if mermaid_code = "" then None else Some mermaid_code)

(* If the LLM embeds ```mermaid...``` blocks inside the content string, they
   all come out of it; the first becomes the diagram (a post has one). *)
let split_out content =
  let rec go content first =
    match extract_one_mermaid content with
    | None -> (content, first)
    | Some (content, code) -> go content (if first = None then code else first) in
  go content None

(* --- Cleaning ---
   Models write mermaid that renders as an empty box: labels with
   parentheses, quotes, ">=" or colons unquoted, "\n" escaped twice, a copy
   of the prompt's "A --> B" shape, nodes with no edges.  [clean]
   fixes what it can — every node and edge label is quoted, so its text can't
   break the syntax — and returns None for anything not worth showing. *)

let is_id_char = function 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' -> true | _ -> false

(* Node shapes, longest opener first so "((" wins over "(". *)
let node_shapes = [
  "((", "))"; "([", "])"; "[[", "]]"; "[(", ")]"; "{{", "}}";
  "[", "]"; "(", ")"; "{", "}";
]

let starts_at s i p =
  let n = String.length p in
  i + n <= String.length s && String.sub s i n = p

(* A label as a quoted mermaid string: kept if already quoted, else wrapped,
   with inner double quotes turned into mermaid's #quot; entity. *)
(* Does a label say anything?  ("...", "?", "" don't) *)
let meaningful l =
  String.exists (fun c -> match c with
    | 'a'..'z' | 'A'..'Z' | '0'..'9' -> true | c -> Char.code c >= 0x80) l

let quote_label l =
  let l = String.trim l in
  let n = String.length l in
  if n >= 2 && l.[0] = '"' && l.[n - 1] = '"' then l
  else "\"" ^ Str.global_replace (Str.regexp_string "\"") "#quot;" l ^ "\""

(* End of the label opened at [i] (just past the opener): the index of a
   [closer] at bracket depth 0 (nested pairs of the opener's own bracket are
   skipped, so "e[v/x]" stays inside its label), outside quoted text. *)
let find_closer line i opener closer =
  let o = opener.[0] in
  let c = match o with '[' -> ']' | '(' -> ')' | _ -> '}' in
  let n = String.length line in
  let rec go j depth in_str =
    if j >= n then None
    else if in_str then go (j + 1) depth (line.[j] <> '"')
    else if line.[j] = '"' then go (j + 1) depth true
    else if depth = 0 && starts_at line j closer then Some j
    else if line.[j] = o then go (j + 1) (depth + 1) false
    else if line.[j] = c then go (j + 1) (max 0 (depth - 1)) false
    else go (j + 1) depth false
  in
  go i 0 false

(* Is the word ending at [i] (exclusive) the text of an open link, as in
   "A -- text --> B"?  Then it comes right after a bare "--", "==" or "-.". *)
let after_open_link line i =
  let rec word_start j = if j > 0 && is_id_char line.[j - 1] then word_start (j - 1) else j in
  let rec skip_sp j = if j > 0 && line.[j - 1] = ' ' then skip_sp (j - 1) else j in
  let e = skip_sp (word_start i) in
  let rec link_start j =
    if j > 0 && (line.[j - 1] = '-' || line.[j - 1] = '=' || line.[j - 1] = '.')
    then link_start (j - 1) else j in
  let b = link_start e in
  List.mem (String.sub line b (e - b)) ["--"; "=="; "-."]

(* Quote every node label (id[...], id(...), id{...}, ...) and edge label
   (|...|) in one flowchart line.  Returns the line, how many labels it has,
   and whether it is well formed (every label closed, no link left
   dangling at the end of the line). *)
let quote_line line =
  let n = String.length line in
  let buf = Buffer.create (n + 16) in
  let labels = ref 0 in
  let ok = ref true in
  let rec go i =
    if i >= n then ()
    else
      let after_id = i > 0 && is_id_char line.[i - 1] && not (after_open_link line i) in
      match (if after_id then List.find_opt (fun (o, _) -> starts_at line i o) node_shapes
             else None) with
      | Some (o, c) ->
        (match find_closer line (i + String.length o) o c with
         | Some j ->
           let start = i + String.length o in
           Buffer.add_string buf o;
           let label = String.sub line start (j - start) in
           Buffer.add_string buf (quote_label label);
           Buffer.add_string buf c;
           if meaningful label then incr labels;
           go (j + String.length c)
         | None -> ok := false; Buffer.add_string buf (String.sub line i (n - i)))
      | None when line.[i] = '|' ->
        (match String.index_from_opt line (i + 1) '|' with
         | Some j ->
           Buffer.add_char buf '|';
           let label = String.sub line (i + 1) (j - i - 1) in
           Buffer.add_string buf (quote_label label);
           Buffer.add_char buf '|';
           if meaningful label then incr labels;
           go (j + 1)
         | None -> ok := false; Buffer.add_string buf (String.sub line i (n - i)))
      | None -> Buffer.add_char buf line.[i]; go (i + 1)
  in
  go 0;
  let out = Buffer.contents buf in
  (* a link with no target: "A -->", "A -->|label|" *)
  let dangling = Str.string_match (Str.regexp ".*\\(-->\\|---\\|==>\\|-\\.->\\|\"|\\) *$") out 0 in
  (out, !labels, !ok && not dangling)

(* Lines joined while a label is still open, so a label spanning lines
   ("B[Full Replay" / "Cost: High]") becomes one line. *)
let join_open_labels lines =
  let depth l = String.fold_left (fun (d, q) c ->
      if c = '"' then (d, not q)
      else if q then (d, q)
      else match c with '[' | '(' | '{' -> (d + 1, q) | ']' | ')' | '}' -> (d - 1, q) | _ -> (d, q))
      (0, false) l |> fst in
  let rec go acc pending = function
    | [] -> List.rev (match pending with Some p -> p :: acc | None -> acc)
    | l :: rest ->
      let cur = match pending with Some p -> p ^ " " ^ l | None -> l in
      if depth cur > 0 then go acc (Some cur) rest else go (cur :: acc) None rest
  in
  go [] None lines

(* Links between nodes: -->, <-->, ==>, ---, -.->, --o, --x, each with an
   optional |label|, plus the spaces around them. *)
let link_re =
  Str.regexp "[ \t]*\\(<?-->\\|<?==>\\|---\\|-\\.->\\|--o\\|--x\\)\\(|[^|]*|\\)?[ \t]*"

let statement_keywords = ["subgraph"; "end"; "style"; "classDef"; "class "; "click"; "linkStyle"; "direction"]

(* A node written as bare text that isn't a valid id ("New Leadership",
   "q-nomial") becomes a real node: an id derived from the text (same text,
   same id, so links still meet) labelled with the text. *)
let name_bare_nodes line =
  if List.exists (fun k -> String.starts_with ~prefix:k line) statement_keywords then line
  else
    Str.full_split link_re line
    |> List.map (function
      | Str.Delim d -> d
      | Str.Text t ->
        let w = String.trim t in
        let special = String.exists (fun c -> String.contains "[({&\":|" c) w in
        let open_link = List.exists (fun a -> Str.string_match (Str.regexp (".*" ^ Str.quote a)) w 0)
                          ["--"; "=="; "-."] in
        if w = "" || special || open_link || String.for_all is_id_char w then t
        else Printf.sprintf "n%s[%s]" (String.sub (Digest.to_hex (Digest.string w)) 0 6) w)
    |> String.concat ""

let has_edge line =
  List.exists (fun a -> Str.string_match (Str.regexp (".*" ^ Str.quote a)) line 0)
    ["--"; "=="; "-."]

let clean raw =
  let s = String.trim raw in
  (* "\n" written as an escape (JSON escaped twice): undo it *)
  let s =
    if String.contains s '\n' || not (Str.string_match (Str.regexp ".*\\\\n") s 0) then s
    else s |> Str.global_replace (Str.regexp_string "\\n") "\n"
           |> Str.global_replace (Str.regexp_string "\\\"") "\""
  in
  let lines =
    String.split_on_char '\n' s
    |> List.map String.trim
    |> List.filter (fun l -> l <> "" && l <> "mermaid"
                             && not (String.starts_with ~prefix:"```" l))
  in
  match lines with
  | header :: body
    when (String.starts_with ~prefix:"flowchart" header
          || String.starts_with ~prefix:"graph" header)
         && body <> [] ->
    let body = join_open_labels body in
    let quoted = List.map (fun l -> quote_line (name_bare_nodes l)) body in
    let labels = List.fold_left (fun n (_, k, _) -> n + k) 0 quoted in
    (* ids carry the meaning when there are no labels ("Spanner --> Paxos");
       if they are all one or two characters too, it's a bare "A --> B" *)
    let words = Str.full_split (Str.regexp "[A-Za-z0-9_]+") (String.concat " " body)
                |> List.filter_map (function Str.Delim w -> Some w | Str.Text _ -> None) in
    let meaningless = labels = 0 && List.for_all (fun w -> String.length w <= 2) words in
    if not (List.exists has_edge body)                       (* unconnected boxes *)
    || meaningless
    || List.exists (fun (_, _, ok) -> not ok) quoted         (* broken syntax *)
    then None
    else Some (String.concat "\n" (header :: List.map (fun (l, _, _) -> "    " ^ l) quoted))
  | _ -> None
