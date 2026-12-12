(* Plain text from HTML: enough to read an article, not a browser.
   - The main region is picked: <main> (its article, when it holds just
     one), else the largest <article>, else <body>, else everything.
   - Scripts, styles, navigation, asides, footers, forms and comments are
     dropped with their content.
   - Block elements become line breaks, headings "#" lines, list items "- ".
   - Entities are decoded; whitespace is collapsed. *)

(* --- Entities --- *)

let utf8_of_code cp =
  let out = Buffer.create 4 in
  (try Buffer.add_utf_8_uchar out (Uchar.of_int cp) with Invalid_argument _ -> ());
  Buffer.contents out

let named_entities =
  [ ("amp", "&"); ("lt", "<"); ("gt", ">"); ("quot", "\""); ("apos", "'"); ("nbsp", " ")
  ; ("mdash", "\u{2014}"); ("ndash", "\u{2013}"); ("hellip", "\u{2026}")
  ; ("lsquo", "\u{2018}"); ("rsquo", "\u{2019}"); ("ldquo", "\u{201C}"); ("rdquo", "\u{201D}")
  ; ("laquo", "\u{00AB}"); ("raquo", "\u{00BB}"); ("bull", "\u{2022}"); ("middot", "\u{00B7}")
  ; ("copy", "\u{00A9}"); ("reg", "\u{00AE}"); ("trade", "\u{2122}"); ("deg", "\u{00B0}")
  ; ("times", "\u{00D7}"); ("minus", "\u{2212}"); ("euro", "\u{20AC}"); ("pound", "\u{00A3}")
  ; ("shy", ""); ("zwj", ""); ("zwnj", "")
  ]

(* What an entity's name (between '&' and ';') stands for: "#NNN" and
   "#xHH" by code, others by name. *)
let entity name =
  let numeric = String.length name > 1 && name.[0] = '#' in
  if not numeric then List.assoc_opt name named_entities
  else begin
    let num = String.sub name 1 (String.length name - 1) in
    let hex = String.length num > 1 && (num.[0] = 'x' || num.[0] = 'X') in
    let code =
      if hex then int_of_string_opt ("0x" ^ String.sub num 1 (String.length num - 1))
      else int_of_string_opt num
    in
    Option.map utf8_of_code code
  end

(* Decode &name; &#NNN; &#xHH;  — unknown entities are left as written. *)
let decode_entities s =
  let n = String.length s in
  let out = Buffer.create n in
  let literal_amp i =
    Buffer.add_char out '&';
    i + 1
  in
  (* at an '&': the entity it starts, if any; -> where to go on *)
  let at_amp i =
    match String.index_from_opt s i ';' with
    | Some j when j - i <= 10 ->
        (match entity (String.sub s (i + 1) (j - i - 1)) with
         | Some text ->
             Buffer.add_string out text;
             j + 1
         | None -> literal_amp i)
    | _ -> literal_amp i
  in
  let rec go i =
    if i < n then
      if s.[i] = '&' then go (at_amp i)
      else begin
        Buffer.add_char out s.[i];
        go (i + 1)
      end
  in
  if not (String.contains s '&') then s
  else begin
    go 0;
    Buffer.contents out
  end

(* --- Tags --- *)

let is_name_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | ':' | '_' -> true
  | _ -> false

(* Index just past the '>' closing the tag that starts at [i] (quotes in
   attribute values may contain '>'). *)
let tag_end s i =
  let n = String.length s in
  let rec go j quote =
    if j >= n then n
    else
      match quote, s.[j] with
      | None, '>' -> j + 1
      | None, (('"' | '\'') as q) -> go (j + 1) (Some q)
      | Some q, c when c = q -> go (j + 1) None
      | _ -> go (j + 1) quote
  in
  go (i + 1) None

(* Tag at [i] ('<' at s.[i]): (closing?, lowercase name). *)
let tag_name s i =
  let n = String.length s in
  let closing = i + 1 < n && s.[i + 1] = '/' in
  let start = if closing then i + 2 else i + 1 in
  let rec stop j = if j < n && is_name_char s.[j] then stop (j + 1) else j in
  let name = String.sub s start (stop start - start) in
  (closing, String.lowercase_ascii name)

(* Case-insensitive search for [needle] (lowercase) from [from]. *)
let find_ci lower needle from =
  let n = String.length lower in
  let m = String.length needle in
  let rec go i =
    if i + m > n then None
    else if String.sub lower i m = needle then Some i
    else go (i + 1)
  in
  go from

let dropped =
  [ "script"; "style"; "noscript"; "nav"; "aside"; "footer"; "form"
  ; "button"; "iframe"; "svg"; "template"; "select"; "head"
  ]

let block =
  [ "p"; "div"; "br"; "section"; "article"; "main"; "header"; "blockquote"
  ; "pre"; "ul"; "ol"; "table"; "tr"; "dl"; "dt"; "dd"; "figure"
  ; "figcaption"; "hr"; "address"; "details"; "summary"
  ]

(* --- Main region --- *)

(* Contents of each <tag>...</tag> in [s], in order. *)
let regions s tag =
  let lower = String.lowercase_ascii s in
  let opening = "<" ^ tag in
  let closing = "</" ^ tag in
  let rec go from found =
    match find_ci lower opening from with
    | None -> List.rev found
    | Some i ->
        let after = i + String.length opening in
        let longer_name = after < String.length s && is_name_char s.[after] in   (* <articles> *)
        if longer_name then go after found
        else
          let body_start = tag_end s i in
          match find_ci lower closing body_start with
          | None -> List.rev found
          | Some j ->
              let body = String.sub s body_start (j - body_start) in
              go (j + String.length closing) (body :: found)
  in
  go 0 []

let largest regions =
  let longer a b = if String.length b > String.length a then b else a in
  match regions with
  | [] -> None
  | first :: rest -> Some (List.fold_left longer first rest)

(* <main> is the page's dominant content; an <article> is any
   self-contained piece — the post, or each card of a listing.  So: the one
   article in <main>; <main> itself when it holds several (a post with
   related-post cards) or none; without a <main>, the largest article. *)
let main_region s =
  let in_main main =
    match regions main "article" with
    | [ article ] -> article
    | _ -> main
  in
  let without_main () =
    match largest (regions s "article") with
    | Some article -> article
    | None -> Option.value (largest (regions s "body")) ~default:s
  in
  match largest (regions s "main") with
  | Some main -> in_main main
  | None -> without_main ()

(* --- Conversion --- *)

(* Runs of spaces in a line become one; no leading space. *)
let collapse_spaces line =
  let out = Buffer.create (String.length line) in
  let pending_space = ref false in
  let add = function
    | ' ' | '\t' | '\r' -> pending_space := true
    | c ->
        if !pending_space && Buffer.length out > 0 then Buffer.add_char out ' ';
        pending_space := false;
        Buffer.add_char out c
  in
  String.iter add line;
  Buffer.contents out

(* Whitespace collapsed: spaces within lines, blank lines to at most one. *)
let collapse text =
  (* (lines so far, reversed; blank lines just seen) *)
  let keep (lines, blanks) line =
    if line <> "" then (line :: lines, 0)
    else if blanks >= 1 then (lines, blanks + 1)
    else ("" :: lines, blanks + 1)
  in
  String.split_on_char '\n' text
  |> List.map collapse_spaces
  |> List.fold_left keep ([], 1)
  |> fst
  |> List.rev
  |> String.concat "\n"
  |> String.trim

(* Text of an HTML fragment, without picking a region. *)
let of_fragment s =
  let n = String.length s in
  let lower = String.lowercase_ascii s in
  let out = Buffer.create (n / 2) in
  let newline () = Buffer.add_char out '\n' in
  (* line breaks in the source are spaces, except inside <pre> *)
  let in_pre = ref 0 in
  let starts_with prefix i = i + String.length prefix <= n && String.sub s i (String.length prefix) = prefix in
  (* what a tag adds to the text *)
  let on_tag closing name =
    match name with
    | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" ->
        newline ();
        newline ();
        if not closing then begin
          let level = Char.code name.[1] - Char.code '0' in
          Buffer.add_string out (String.make level '#' ^ " ")
        end
    | "li" ->
        if not closing then begin
          newline ();
          Buffer.add_string out "- "
        end
    | "td" | "th" ->
        Buffer.add_char out ' '
    | b when List.mem b block ->
        newline ();
        if b = "pre" then in_pre := max 0 (!in_pre + if closing then -1 else 1);
        if b = "p" || b = "blockquote" || b = "pre" then newline ()
    | _ ->
        ()
  in
  let rec go i =
    if i >= n then ()
    else if s.[i] <> '<' then text i
    else if starts_with "<!--" i then comment i
    else if i + 1 < n && (s.[i + 1] = '!' || s.[i + 1] = '?') then go (tag_end s i)
    else if i + 1 < n && not (s.[i + 1] = '/' || is_name_char s.[i + 1]) then literal_lt i
    else tag i
  and text i =
    let c =
      match s.[i] with
      | ('\n' | '\r') when !in_pre = 0 -> ' '
      | c -> c
    in
    Buffer.add_char out c;
    go (i + 1)
  and comment i =
    match find_ci lower "-->" (i + 4) with
    | Some j -> go (j + 3)
    | None -> ()
  and literal_lt i =
    Buffer.add_char out '<';
    go (i + 1)
  and tag i =
    let closing, name = tag_name s i in
    let after = tag_end s i in
    if (not closing) && List.mem name dropped then
      (* skip the element and everything in it *)
      match find_ci lower ("</" ^ name) after with
      | Some j -> go (tag_end s j)
      | None -> ()
    else begin
      on_tag closing name;
      go after
    end
  in
  go 0;
  collapse (decode_entities (Buffer.contents out))

(* Text of a whole page: its main region. *)
let of_html html = of_fragment (main_region html)

(* Inline text (a title): tags and line breaks removed. *)
let inline html =
  of_fragment html
  |> String.split_on_char '\n'
  |> List.filter (( <> ) "")
  |> String.concat " "
