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
    if after < String.length s && Html_text.is_name_char s.[after] then find_open s ls name after
    else Some i

(* Every "<name ...>...</name>" in [s]: (opening tag, inner text). *)
let elements s name =
  let ls = lower s in
  let close = "</" ^ name in
  let rec go from acc =
    match find_open s ls name from with
    | None -> List.rev acc
    | Some i ->
      let te = Html_text.tag_end s i in
      let tag = String.sub s i (te - i) in
      if String.length tag >= 2 && tag.[String.length tag - 2] = '/' then
        go te ((tag, "") :: acc)                     (* <name ... /> *)
      else
        match Html_text.find_ci ls close te with
        | None -> List.rev acc
        | Some j -> go (Html_text.tag_end s j) ((tag, String.sub s te (j - te)) :: acc)
  in
  go 0 []

(* Text content: CDATA sections taken verbatim, everything else entity-decoded. *)
let text inner =
  let s = String.trim inner in
  let ls = lower s in
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i >= n then ()
    else match Html_text.find_ci ls "<![cdata[" i with
      | Some j ->
        Buffer.add_string b (Html_text.decode_entities (String.sub s i (j - i)));
        (match Html_text.find_ci ls "]]>" (j + 9) with
         | Some k -> Buffer.add_string b (String.sub s (j + 9) (k - j - 9)); go (k + 3)
         | None -> Buffer.add_string b (String.sub s (j + 9) (n - j - 9)))
      | None -> Buffer.add_string b (Html_text.decode_entities (String.sub s i (n - i)))
  in
  go 0;
  String.trim (Buffer.contents b)

let first block names =
  List.find_map (fun name ->
    match elements block name with
    | (_, inner) :: _ -> let t = text inner in if t = "" then None else Some t
    | [] -> None) names
  |> Option.value ~default:""

(* Value of attribute [name] in an opening tag. *)
let attr tag name =
  let lt = lower tag in
  let rec go from =
    match Html_text.find_ci lt (name ^ "=") from with
    | None -> None
    | Some i when i > 0 && Html_text.is_name_char lt.[i - 1] -> go (i + 1)
    | Some i ->
      let v = i + String.length name + 1 in
      if v >= String.length tag then None
      else match tag.[v] with
        | ('"' | '\'') as q ->
          (match String.index_from_opt tag (v + 1) q with
           | Some e -> Some (Html_text.decode_entities (String.sub tag (v + 1) (e - v - 1)))
           | None -> None)
        | _ ->
          let rec stop j = if j < String.length tag && tag.[j] <> ' ' && tag.[j] <> '>'
                                && tag.[j] <> '/' then stop (j + 1) else j in
          Some (String.sub tag v (stop v - v))
  in
  go 0

(* Atom: the rel="alternate" (or rel-less) link's href. *)
let atom_link block =
  elements block "link"
  |> List.find_map (fun (tag, _) ->
       match attr tag "rel" with
       | None | Some "alternate" -> attr tag "href"
       | Some _ -> None)
  |> Option.value ~default:""

let make ~id ~title ~link ~date ~summary ~content =
  let title = Html_text.inline title in
  let id =
    if id <> "" then id
    else if link <> "" then link
    else Digest.to_hex (Digest.string (title ^ "\n" ^ date ^ "\n" ^ summary)) in
  { id; title = (if title = "" then link else title); link; date; summary; content }

let rss_item block =
  let link = first block ["link"] in
  make ~id:(first block ["guid"]) ~title:(first block ["title"]) ~link
    ~date:(first block ["pubdate"; "dc:date"])
    ~summary:(first block ["description"]) ~content:(first block ["content:encoded"])

let atom_entry block =
  make ~id:(first block ["id"]) ~title:(first block ["title"]) ~link:(atom_link block)
    ~date:(first block ["updated"; "published"])
    ~summary:(first block ["summary"]) ~content:(first block ["content"])

(* Items of a feed, in feed order.  Raises if [body] isn't a feed at all, so
   an error page is never taken for an empty feed. *)
let parse body =
  let ls = lower body in
  let has tag = Option.is_some (find_open body ls tag 0) in
  if has "feed" then List.map (fun (_, b) -> atom_entry b) (elements body "entry")
  else if has "rss" || has "rdf:rdf" || has "channel" then
    List.map (fun (_, b) -> rss_item b) (elements body "item")
  else failwith "not an RSS or Atom feed"
