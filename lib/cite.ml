type t = {
  quote : string;
  page  : int option;
}

let page_join = "\n\x0c"
let page_break = '\x0c'
let max_quote = 400

(* --- Text as people read it ---
   [text] folded for comparing: lower-case, any run of whitespace one
   space, curly quotes straight, "word-\nrest" joined.  With it, where each
   folded byte came from in [text]. *)

let is_space = function
  | ' ' | '\n' | '\r' | '\t' | '\x0c' -> true
  | _ -> false

(* curly quotes and dashes, as their plain forms: (UTF-8 bytes, plain) *)
let plain_forms =
  [ ("\xe2\x80\x98", "'"); ("\xe2\x80\x99", "'"); ("\xe2\x80\x9c", "\""); ("\xe2\x80\x9d", "\"")
  ; ("\xe2\x80\x93", "-"); ("\xe2\x80\x94", "-")
  ]

let fold ?(from = 0) ?until text =
  let stop = Option.value ~default:(String.length text) until in
  let out = Buffer.create (stop - from) in
  let origin = ref [] in
  let add c i =
    Buffer.add_char out c;
    origin := i :: !origin
  in
  let rec go i last_space =
    if i >= stop then ()
    else
      match text.[i] with
      (* "infor-\nmation" -> "information" *)
      | '-' when i + 1 < stop && text.[i + 1] = '\n' -> go (i + 2) false
      | c when is_space c ->
          if not last_space && Buffer.length out > 0 then add ' ' i;
          go (i + 1) true
      | _ ->
          (match List.find_opt (fun (u, _) -> Util.starts_at text i u) plain_forms with
           | Some (u, p) ->
               add p.[0] i;
               go (i + String.length u) false
           | None ->
               add (Char.lowercase_ascii text.[i]) i;
               go (i + 1) false)
  in
  go from false;
  (* a trailing space never helps a match *)
  let folded = String.trim (Buffer.contents out) in
  (folded, Array.of_list (List.rev !origin))

let find ?from ?until text ~quote =
  let q, _ = fold quote in
  if String.length q < 8 then None   (* too short to tell one place from another *)
  else
    let t, origin = fold ?from ?until text in
    let n = String.length t and m = String.length q in
    let rec matches i j = j = m || (t.[i + j] = q.[j] && matches i (j + 1)) in
    let rec scan i =
      if i + m > n then None
      else if matches i 0 then Some origin.(i)
      else scan (i + 1)
    in
    scan 0

let page_at text offset =
  if not (String.contains text page_break) then None
  else
    let breaks = ref 0 in
    String.iteri (fun i c -> if i < offset && c = page_break then incr breaks) text;
    Some (!breaks + 1)

let locate ~text ~start ~stop quote =
  let quote = String.trim quote in
  if quote = "" || String.length quote > max_quote then None
  else
    find ~from:start ~until:stop text ~quote
    |> Option.map (fun at -> { quote; page = page_at text at })
