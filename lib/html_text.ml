(* Plain text from HTML: enough to read an article, not a browser.
   - The main region is picked: <main> (its article, when it holds just
     one), else the largest <article>, else <body>, else everything.
   - Scripts, styles, navigation, asides, footers, forms and comments are
     dropped with their content.
   - Block elements become line breaks, headings "#" lines, list items "- ".
   - Entities are decoded; whitespace is collapsed. *)

(* --- Entities --- *)

let utf8_of_code cp =
  let b = Buffer.create 4 in
  (try Buffer.add_utf_8_uchar b (Uchar.of_int cp) with Invalid_argument _ -> ());
  Buffer.contents b

let named_entities = [
  "amp", "&"; "lt", "<"; "gt", ">"; "quot", "\""; "apos", "'"; "nbsp", " ";
  "mdash", "\u{2014}"; "ndash", "\u{2013}"; "hellip", "\u{2026}";
  "lsquo", "\u{2018}"; "rsquo", "\u{2019}"; "ldquo", "\u{201C}"; "rdquo", "\u{201D}";
  "laquo", "\u{00AB}"; "raquo", "\u{00BB}"; "bull", "\u{2022}"; "middot", "\u{00B7}";
  "copy", "\u{00A9}"; "reg", "\u{00AE}"; "trade", "\u{2122}"; "deg", "\u{00B0}";
  "times", "\u{00D7}"; "minus", "\u{2212}"; "euro", "\u{20AC}"; "pound", "\u{00A3}";
  "shy", ""; "zwj", ""; "zwnj", "";
]

(* Decode &name; &#NNN; &#xHH;  — unknown entities are left as written. *)
let decode_entities s =
  if not (String.contains s '&') then s
  else begin
    let n = String.length s in
    let buf = Buffer.create n in
    let rec go i =
      if i >= n then ()
      else if s.[i] <> '&' then (Buffer.add_char buf s.[i]; go (i + 1))
      else
        match String.index_from_opt s i ';' with
        | Some j when j - i <= 10 ->
          let name = String.sub s (i + 1) (j - i - 1) in
          let decoded =
            if String.length name > 1 && name.[0] = '#' then
              let num = String.sub name 1 (String.length name - 1) in
              let code =
                if String.length num > 1 && (num.[0] = 'x' || num.[0] = 'X')
                then int_of_string_opt ("0x" ^ String.sub num 1 (String.length num - 1))
                else int_of_string_opt num in
              Option.map utf8_of_code code
            else List.assoc_opt name named_entities
          in
          (match decoded with
           | Some d -> Buffer.add_string buf d; go (j + 1)
           | None -> Buffer.add_char buf '&'; go (i + 1))
        | _ -> Buffer.add_char buf '&'; go (i + 1)
    in
    go 0;
    Buffer.contents buf
  end

(* --- Tags --- *)

let is_name_char = function
  | 'a'..'z' | 'A'..'Z' | '0'..'9' | '-' | ':' | '_' -> true | _ -> false

(* Index just past the '>' closing the tag that starts at [i] (quotes in
   attribute values may contain '>'). *)
let tag_end s i =
  let n = String.length s in
  let rec go j quote =
    if j >= n then n
    else match quote, s.[j] with
      | None, '>' -> j + 1
      | None, ('"' | '\'' as q) -> go (j + 1) (Some q)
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
  let e = stop start in
  (closing, String.lowercase_ascii (String.sub s start (e - start)))

(* Case-insensitive search for [needle] (lowercase) from [from]. *)
let find_ci lower needle from =
  let n = String.length lower and m = String.length needle in
  let rec go i =
    if i + m > n then None
    else if String.sub lower i m = needle then Some i
    else go (i + 1)
  in
  go from

let dropped = ["script"; "style"; "noscript"; "nav"; "aside"; "footer"; "form";
               "button"; "iframe"; "svg"; "template"; "select"; "head"]

let block = ["p"; "div"; "br"; "section"; "article"; "main"; "header"; "blockquote";
             "pre"; "ul"; "ol"; "table"; "tr"; "dl"; "dt"; "dd"; "figure";
             "figcaption"; "hr"; "address"; "details"; "summary"]

(* --- Main region --- *)

(* Contents of each <tag>...</tag> in [s], in order. *)
let regions s tag =
  let lower = String.lowercase_ascii s in
  let open_ = "<" ^ tag and close = "</" ^ tag in
  let rec go from acc =
    match find_ci lower open_ from with
    | None -> List.rev acc
    | Some i ->
      let after = i + String.length open_ in
      if after < String.length s && is_name_char s.[after] then go after acc  (* <articles> *)
      else
        let body_start = tag_end s i in
        match find_ci lower close body_start with
        | None -> List.rev acc
        | Some j -> go (j + String.length close) (String.sub s body_start (j - body_start) :: acc)
  in
  go 0 []

let largest = function
  | [] -> None
  | r :: rs -> Some (List.fold_left (fun a b -> if String.length b > String.length a then b else a) r rs)

(* <main> is the page's dominant content; an <article> is any
   self-contained piece — the post, or each card of a listing.  So: the one
   article in <main>; <main> itself when it holds several (a post with
   related-post cards) or none; without a <main>, the largest article. *)
let main_region s =
  match largest (regions s "main") with
  | Some m -> (match regions m "article" with [a] -> a | _ -> m)
  | None ->
    match largest (regions s "article") with
    | Some a -> a
    | None -> Option.value (largest (regions s "body")) ~default:s

(* --- Conversion --- *)

let collapse text =
  String.split_on_char '\n' text
  |> List.map (fun l ->
       let b = Buffer.create (String.length l) in
       let space = ref false in
       String.iter (fun c -> match c with
         | ' ' | '\t' | '\r' -> space := true
         | c -> if !space && Buffer.length b > 0 then Buffer.add_char b ' ';
                space := false; Buffer.add_char b c) l;
       Buffer.contents b)
  |> List.fold_left (fun (acc, blanks) l ->
       if l = "" then (if blanks >= 1 then (acc, blanks + 1) else ("" :: acc, blanks + 1))
       else (l :: acc, 0)) ([], 1)
  |> fst |> List.rev |> String.concat "\n" |> String.trim

(* Text of an HTML fragment, without picking a region. *)
let of_fragment html =
  let s = html in
  let n = String.length s in
  let lower = String.lowercase_ascii s in
  let buf = Buffer.create (n / 2) in
  let nl () = Buffer.add_char buf '\n' in
  (* line breaks in the source are spaces, except inside <pre> *)
  let in_pre = ref 0 in
  let rec go i =
    if i >= n then ()
    else if s.[i] <> '<' then begin
      Buffer.add_char buf (match s.[i] with '\n' | '\r' when !in_pre = 0 -> ' ' | c -> c);
      go (i + 1)
    end
    else if i + 4 <= n && String.sub s i 4 = "<!--" then
      (match find_ci lower "-->" (i + 4) with Some j -> go (j + 3) | None -> ())
    else if i + 1 < n && (s.[i + 1] = '!' || s.[i + 1] = '?') then go (tag_end s i)
    else if i + 1 < n && not (s.[i + 1] = '/' || is_name_char s.[i + 1]) then
      (Buffer.add_char buf '<'; go (i + 1))          (* a literal '<' *)
    else
      let closing, name = tag_name s i in
      let e = tag_end s i in
      if not closing && List.mem name dropped then
        (* skip the element and everything in it *)
        match find_ci lower ("</" ^ name) e with
        | Some j -> go (tag_end s j)
        | None -> ()
      else begin
        (match name with
         | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" ->
           nl (); nl ();
           if not closing then
             Buffer.add_string buf (String.make (Char.code name.[1] - Char.code '0') '#' ^ " ")
         | "li" -> if not closing then (nl (); Buffer.add_string buf "- ")
         | "td" | "th" -> Buffer.add_char buf ' '
         | b when List.mem b block -> nl ();
           if b = "pre" then in_pre := max 0 (!in_pre + if closing then -1 else 1);
           if b = "p" || b = "blockquote" || b = "pre" then nl ()
         | _ -> ());
        go e
      end
  in
  go 0;
  collapse (decode_entities (Buffer.contents buf))

(* Text of a whole page: its main region. *)
let of_html html = of_fragment (main_region html)

(* Inline text (a title): tags and line breaks removed. *)
let inline html =
  of_fragment html |> String.split_on_char '\n' |> List.filter (( <> ) "") |> String.concat " "
