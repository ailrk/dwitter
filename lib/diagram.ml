(* The mermaid diagram of a post the model wrote: taken out of the post's
   text when the model put it there ([split_out]), and repaired so it
   renders, or dropped when not worth showing ([clean]).  Plain string work:
   nothing here talks to the model. *)

let starts_at s i prefix =
  let n = String.length prefix in
  i + n <= String.length s && String.sub s i n = prefix

(* The first index at or after [from] where [prefix] starts. *)
let rec find_from s prefix from =
  if from + String.length prefix > String.length s then None
  else if starts_at s from prefix then Some from
  else find_from s prefix (from + 1)

(* --- Taking diagrams out of a post --- *)

(* [before] and [after] joined by a blank line, either may be empty. *)
let join_parts before after =
  match before, after with
  | "", "" -> ""
  | b, "" -> b
  | "", a -> a
  | b, a -> b ^ "\n\n" ^ a

(* The first ```mermaid...``` block in [content]: (content without it, its
   code if not empty); None when there is no block. *)
let extract_one_mermaid content =
  let open_tag = "```mermaid" in
  let close_tag = "```" in
  let n = String.length content in
  let rec skip_blank i =
    if i < n && (content.[i] = ' ' || content.[i] = '\r' || content.[i] = '\n') then skip_blank (i + 1)
    else i
  in
  let take open_pos =
    let code_start = skip_blank (open_pos + String.length open_tag) in
    let close_pos = Option.value ~default:n (find_from content close_tag code_start) in
    let code = String.trim (String.sub content code_start (close_pos - code_start)) in
    let close_end = if close_pos < n then close_pos + String.length close_tag else n in
    let before = String.trim (String.sub content 0 open_pos) in
    let after = String.trim (String.sub content close_end (n - close_end)) in
    (join_parts before after, if code = "" then None else Some code)
  in
  find_from content open_tag 0
  |> Option.map take

(* If the LLM embeds ```mermaid...``` blocks inside the content string, they
   all come out of it; the first becomes the diagram (a post has one). *)
let split_out content =
  let rec go content first =
    match extract_one_mermaid content with
    | None -> (content, first)
    | Some (rest, code) -> go rest (if first = None then code else first)
  in
  go content None

(* --- Cleaning ---
   Models write mermaid that renders as an empty box: labels with
   parentheses, quotes, ">=" or colons unquoted, "\n" escaped twice, a copy
   of the prompt's "A --> B" shape, nodes with no edges.  [clean]
   fixes what it can — every node and edge label is quoted, so its text can't
   break the syntax — and returns None for anything not worth showing. *)

let is_id_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

(* Node shapes, longest opener first so "((" wins over "(". *)
let node_shapes =
  [ ("((", "))"); ("([", "])"); ("[[", "]]"); ("[(", ")]"); ("{{", "}}")
  ; ("[", "]"); ("(", ")"); ("{", "}")
  ]

(* Does a label say anything?  ("...", "?", "" don't) *)
let meaningful label =
  let says = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | c -> Char.code c >= 0x80
  in
  String.exists says label

(* A label as a quoted mermaid string: kept if already quoted, else wrapped,
   with inner double quotes turned into mermaid's #quot; entity. *)
let quote_label label =
  let label = String.trim label in
  let n = String.length label in
  let quoted = n >= 2 && label.[0] = '"' && label.[n - 1] = '"' in
  if quoted then label
  else "\"" ^ Str.global_replace (Str.regexp_string "\"") "#quot;" label ^ "\""

(* End of the label opened at [i] (just past the opener): the index of a
   [closer] at bracket depth 0 (nested pairs of the opener's own bracket are
   skipped, so "e[v/x]" stays inside its label), outside quoted text. *)
let find_closer line i opener closer =
  let opening = opener.[0] in
  let closing =
    match opening with
    | '[' -> ']'
    | '(' -> ')'
    | _ -> '}'
  in
  let n = String.length line in
  let rec go j depth in_string =
    if j >= n then None
    else if in_string then go (j + 1) depth (line.[j] <> '"')
    else if line.[j] = '"' then go (j + 1) depth true
    else if depth = 0 && starts_at line j closer then Some j
    else if line.[j] = opening then go (j + 1) (depth + 1) false
    else if line.[j] = closing then go (j + 1) (max 0 (depth - 1)) false
    else go (j + 1) depth false
  in
  go i 0 false

(* Is the word ending at [i] (exclusive) the text of an open link, as in
   "A -- text --> B"?  Then it comes right after a bare "--", "==" or "-.". *)
let after_open_link line i =
  let rec back_while keep j = if j > 0 && keep line.[j - 1] then back_while keep (j - 1) else j in
  let is_link_char c = c = '-' || c = '=' || c = '.' in
  let link_end = back_while (( = ) ' ') (back_while is_id_char i) in
  let link_start = back_while is_link_char link_end in
  List.mem (String.sub line link_start (link_end - link_start)) [ "--"; "=="; "-." ]

(* a link with no target: "A -->", "A -->|label|" *)
let dangling_link = Str.regexp ".*\\(-->\\|---\\|==>\\|-\\.->\\|\"|\\) *$"

(* Quote every node label (id[...], id(...), id{...}, ...) and edge label
   (|...|) in one flowchart line.  Returns the line, how many labels it has,
   and whether it is well formed (every label closed, no link left
   dangling at the end of the line). *)
let quote_line line =
  let n = String.length line in
  let out = Buffer.create (n + 16) in
  let labels = ref 0 in
  let closed = ref true in
  (* the label between [start] and [stop], quoted, inside its brackets *)
  let add_label opener start stop closer =
    let label = String.sub line start (stop - start) in
    Buffer.add_string out opener;
    Buffer.add_string out (quote_label label);
    Buffer.add_string out closer;
    if meaningful label then incr labels
  in
  (* a label never closed: the rest of the line as it is *)
  let unclosed i =
    closed := false;
    Buffer.add_string out (String.sub line i (n - i))
  in
  let node_shape_at i =
    let after_id = i > 0 && is_id_char line.[i - 1] && not (after_open_link line i) in
    if after_id then List.find_opt (fun (opener, _) -> starts_at line i opener) node_shapes else None
  in
  let rec go i =
    if i < n then
      match node_shape_at i with
      | Some (opener, closer) -> node_label i opener closer
      | None when line.[i] = '|' -> edge_label i
      | None ->
          Buffer.add_char out line.[i];
          go (i + 1)
  and node_label i opener closer =
    let start = i + String.length opener in
    match find_closer line start opener closer with
    | Some stop ->
        add_label opener start stop closer;
        go (stop + String.length closer)
    | None -> unclosed i
  and edge_label i =
    match String.index_from_opt line (i + 1) '|' with
    | Some stop ->
        add_label "|" (i + 1) stop "|";
        go (stop + 1)
    | None -> unclosed i
  in
  go 0;
  let quoted = Buffer.contents out in
  let dangling = Str.string_match dangling_link quoted 0 in
  (quoted, !labels, !closed && not dangling)

(* Lines joined while a label is still open, so a label spanning lines
   ("B[Full Replay" / "Cost: High]") becomes one line. *)
let join_open_labels lines =
  (* bracket depth outside quotes *)
  let depth line =
    let step (depth, in_quote) c =
      match c with
      | '"' -> (depth, not in_quote)
      | _ when in_quote -> (depth, in_quote)
      | '[' | '(' | '{' -> (depth + 1, in_quote)
      | ']' | ')' | '}' -> (depth - 1, in_quote)
      | _ -> (depth, in_quote)
    in
    fst (String.fold_left step (0, false) line)
  in
  let rec go joined pending = function
    | [] -> List.rev (Option.to_list pending @ joined)
    | line :: rest ->
        let current =
          match pending with
          | Some p -> p ^ " " ^ line
          | None -> line
        in
        if depth current > 0 then go joined (Some current) rest
        else go (current :: joined) None rest
  in
  go [] None lines

(* Links between nodes: -->, <-->, ==>, ---, -.->, --o, --x, each with an
   optional |label|, plus the spaces around them. *)
let link_re =
  Str.regexp "[ \t]*\\(<?-->\\|<?==>\\|---\\|-\\.->\\|--o\\|--x\\)\\(|[^|]*|\\)?[ \t]*"

let statement_keywords =
  [ "subgraph"; "end"; "style"; "classDef"; "class "; "click"; "linkStyle"; "direction" ]

(* Does [s] contain an open link: "--", "==" or "-."? *)
let has_edge s =
  [ "--"; "=="; "-." ]
  |> List.exists (fun link -> Str.string_match (Str.regexp (".*" ^ Str.quote link)) s 0)

(* A node written as bare text that isn't a valid id ("New Leadership",
   "q-nomial") becomes a real node: an id derived from the text (same text,
   same id, so links still meet) labelled with the text. *)
let name_bare_nodes line =
  let name text =
    let word = String.trim text in
    let special = String.exists (fun c -> String.contains "[({&\":|" c) word in
    let already_fine = word = "" || special || has_edge word || String.for_all is_id_char word in
    if already_fine then text
    else
      let id = String.sub (Digest.to_hex (Digest.string word)) 0 6 in
      Printf.sprintf "n%s[%s]" id word
  in
  let part = function
    | Str.Delim link -> link
    | Str.Text text -> name text
  in
  let is_statement = List.exists (fun k -> String.starts_with ~prefix:k line) statement_keywords in
  if is_statement then line
  else
    Str.full_split link_re line
    |> List.map part
    |> String.concat ""

(* "\n" written as an escape (JSON escaped twice): undone *)
let unescape_newlines s =
  let escaped = (not (String.contains s '\n')) && Str.string_match (Str.regexp ".*\\\\n") s 0 in
  if not escaped then s
  else
    s
    |> Str.global_replace (Str.regexp_string "\\n") "\n"
    |> Str.global_replace (Str.regexp_string "\\\"") "\""

let is_flowchart header =
  String.starts_with ~prefix:"flowchart" header || String.starts_with ~prefix:"graph" header

(* The words of the diagram's text: its ids, when there are no labels. *)
let words body =
  Str.full_split (Str.regexp "[A-Za-z0-9_]+") (String.concat " " body)
  |> List.filter_map (function
       | Str.Delim word -> Some word
       | Str.Text _ -> None)

let clean raw =
  let keep line = line <> "" && line <> "mermaid" && not (String.starts_with ~prefix:"```" line) in
  let lines =
    String.trim raw
    |> unescape_newlines
    |> String.split_on_char '\n'
    |> List.map String.trim
    |> List.filter keep
  in
  match lines with
  | header :: body when is_flowchart header && body <> [] ->
      let body = join_open_labels body in
      let quoted = List.map (fun line -> quote_line (name_bare_nodes line)) body in
      let labels = List.fold_left (fun n (_, k, _) -> n + k) 0 quoted in
      (* ids carry the meaning when there are no labels ("Spanner --> Paxos");
         if they are all one or two characters too, it's a bare "A --> B" *)
      let meaningless = labels = 0 && List.for_all (fun w -> String.length w <= 2) (words body) in
      let unconnected = not (List.exists has_edge body) in
      let broken = List.exists (fun (_, _, ok) -> not ok) quoted in
      if unconnected || meaningless || broken then None
      else
        let indented = List.map (fun (line, _, _) -> "    " ^ line) quoted in
        Some (String.concat "\n" (header :: indented))
  | _ -> None
