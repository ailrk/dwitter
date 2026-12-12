(* RSS 2.0, RSS 1.0 (RDF) and Atom feeds, parsed tolerantly: items are found
   by their element names, text with or without CDATA.  Not a validating XML
   parser — feeds in the wild often aren't valid XML anyway. *)

type item = {
  id      : string;   (* guid / atom:id, else the link, else title + date *)
  title   : string;   (* plain text *)
  link    : string;
  date    : string;   (* as written in the feed; "" if none *)
  summary : string;   (* HTML (description / summary) *)
  content : string;   (* HTML (content:encoded / atom content); "" if none *)
}

let lower = String.lowercase_ascii

(* Index of the next "<name" (case-insensitive) at or after [from] that is a
   whole element name: "<item>" / "<item ..." but not "<itemize". *)
let rec find_open s ls name from =
  match Html_text.find_ci ls ("<" ^ name) from with
  | None -> None
  | Some i ->
      let after = i + 1 + String.length name in
      let longer_name = after < String.length s && Html_text.is_name_char s.[after] in
      if longer_name then find_open s ls name after else Some i

(* Every "<name ...>...</name>" in [s]: (opening tag, inner text). *)
let elements s name =
  let ls = lower s in
  let close = "</" ^ name in
  let self_closing tag = String.length tag >= 2 && tag.[String.length tag - 2] = '/' in
  let rec go from found =
    match find_open s ls name from with
    | None -> List.rev found
    | Some i ->
        let tag_end = Html_text.tag_end s i in
        let tag = String.sub s i (tag_end - i) in
        if self_closing tag then go tag_end ((tag, "") :: found)
        else
          match Html_text.find_ci ls close tag_end with
          | None -> List.rev found
          | Some j ->
              let inner = String.sub s tag_end (j - tag_end) in
              go (Html_text.tag_end s j) ((tag, inner) :: found)
  in
  go 0 []

(* Text content: CDATA sections taken verbatim, everything else entity-decoded. *)
let text inner =
  let s = String.trim inner in
  let ls = lower s in
  let n = String.length s in
  let out = Buffer.create n in
  let decoded from upto = Buffer.add_string out (Html_text.decode_entities (String.sub s from (upto - from))) in
  let verbatim from upto = Buffer.add_string out (String.sub s from (upto - from)) in
  let rec go i =
    if i < n then
      match Html_text.find_ci ls "<![cdata[" i with
      | None -> decoded i n
      | Some start ->
          let body = start + 9 in
          decoded i start;
          (match Html_text.find_ci ls "]]>" body with
           | Some stop ->
               verbatim body stop;
               go (stop + 3)
           | None ->
               verbatim body n)
  in
  go 0;
  String.trim (Buffer.contents out)

(* The text of the first of [names] that has some. *)
let first block names =
  let text_of name =
    match elements block name with
    | (_, inner) :: _ ->
        let t = text inner in
        if t = "" then None else Some t
    | [] -> None
  in
  List.find_map text_of names
  |> Option.value ~default:""

(* Value of attribute [name] in an opening tag. *)
let attr tag name =
  let lt = lower tag in
  let n = String.length tag in
  let quoted v quote =
    String.index_from_opt tag (v + 1) quote
    |> Option.map (fun e -> Html_text.decode_entities (String.sub tag (v + 1) (e - v - 1)))
  in
  let unquoted v =
    let rec stop j =
      let ends = j >= n || tag.[j] = ' ' || tag.[j] = '>' || tag.[j] = '/' in
      if ends then j else stop (j + 1)
    in
    Some (String.sub tag v (stop v - v))
  in
  let rec go from =
    match Html_text.find_ci lt (name ^ "=") from with
    | None -> None
    | Some i when i > 0 && Html_text.is_name_char lt.[i - 1] -> go (i + 1)   (* part of a longer name *)
    | Some i ->
        let v = i + String.length name + 1 in
        if v >= n then None
        else
          match tag.[v] with
          | ('"' | '\'') as quote -> quoted v quote
          | _ -> unquoted v
  in
  go 0

(* Atom: the rel="alternate" (or rel-less) link's href. *)
let atom_link block =
  let alternate (tag, _) =
    match attr tag "rel" with
    | None | Some "alternate" -> attr tag "href"
    | Some _ -> None
  in
  elements block "link"
  |> List.find_map alternate
  |> Option.value ~default:""

let make ~id ~title ~link ~date ~summary ~content =
  let title = Html_text.inline title in
  let id =
    if id <> "" then id
    else if link <> "" then link
    else Digest.to_hex (Digest.string (title ^ "\n" ^ date ^ "\n" ^ summary))
  in
  let title = if title = "" then link else title in
  { id; title; link; date; summary; content }

let rss_item block =
  make
    ~id:(first block [ "guid" ])
    ~title:(first block [ "title" ])
    ~link:(first block [ "link" ])
    ~date:(first block [ "pubdate"; "dc:date" ])
    ~summary:(first block [ "description" ])
    ~content:(first block [ "content:encoded" ])

let atom_entry block =
  make
    ~id:(first block [ "id" ])
    ~title:(first block [ "title" ])
    ~link:(atom_link block)
    ~date:(first block [ "updated"; "published" ])
    ~summary:(first block [ "summary" ])
    ~content:(first block [ "content" ])

(* Items of a feed, in feed order.  Raises if [body] isn't a feed at all, so
   an error page is never taken for an empty feed. *)
let parse body =
  let ls = lower body in
  let has tag = Option.is_some (find_open body ls tag 0) in
  let items name parse_one = List.map (fun (_, block) -> parse_one block) (elements body name) in
  if has "feed" then items "entry" atom_entry
  else if has "rss" || has "rdf:rdf" || has "channel" then items "item" rss_item
  else failwith "not an RSS or Atom feed"
