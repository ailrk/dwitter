type kind =
  | Text
  | Number
  | Date
  | Amount
  | Entities
  | Choice of string list
  | Yes_no
  | List

type spec = {
  name        : string;
  label       : string;
  kind        : kind;
  description : string;
  required    : bool;
}

type entity = { entity : string; entity_kind : string }

type value =
  | Text_v     of string
  | Number_v   of float
  | Date_v     of { iso : string; as_written : string }
  | Amount_v   of { amount : float; currency : string; as_written : string }
  | Entities_v of entity list
  | Choice_v   of string
  | Yes_no_v   of bool
  | List_v     of string list

let max_fields = 12

(* the core's own keys in a point *)
let reserved = [ "fact"; "quote"; "tags" ]
let entity_kinds = [ "person"; "organization"; "place"; "other" ]

let kind_name = function
  | Text -> "text"
  | Number -> "number"
  | Date -> "date"
  | Amount -> "amount"
  | Entities -> "entities"
  | Choice _ -> "choice"
  | Yes_no -> "yes_no"
  | List -> "list"

(* --- JSON helpers --- *)

let member k = function
  | `Assoc kv -> List.assoc_opt k kv
  | _ -> None

let trimmed = function
  | Some (`String s) when String.trim s <> "" -> Some (String.trim s)
  | _ -> None

let number = function
  | Some (`Int n) -> Some (float n)
  | Some (`Float f) when Float.is_finite f -> Some f
  | Some (`String s) ->
      (match Float.of_string_opt (String.trim s) with
       | Some f when Float.is_finite f -> Some f
       | _ -> None)
  | _ -> None

(* --- Specs --- *)

(* a list without repeats (by [key]), the first of each kept *)
let uniq key xs =
  List.fold_left (fun acc x -> if List.exists (fun y -> key y = key x) acc then acc else x :: acc) [] xs
  |> List.rev


let valid_name n =
  let ok_char = function 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false in
  String.length n >= 1 && String.length n <= 32
  && (match n.[0] with 'a' .. 'z' -> true | _ -> false)
  && String.for_all ok_char n
  && not (List.mem n reserved)

let spec_to_json s =
  let choices = match s.kind with Choice cs -> [ ("choices", `List (List.map (fun c -> `String c) cs)) ] | _ -> [] in
  `Assoc
    ([ ("name", `String s.name)
     ; ("label", `String s.label)
     ; ("kind", `String (kind_name s.kind))
     ; ("description", `String s.description)
     ; ("required", `Bool s.required)
     ]
     @ choices)

let spec_of_json json =
  let ( let* ) = Result.bind in
  let text ~max k =
    match trimmed (member k json) with
    | Some s when String.length s <= max -> Ok s
    | Some _ -> Error (Printf.sprintf "%s is over %d characters" k max)
    | None -> Error (k ^ " is missing")
  in
  let* name = text ~max:32 "name" in
  let* () =
    if valid_name name then Ok ()
    else Error (Printf.sprintf "field %S: a lower-case name (letters, digits, '_'), not fact, quote or tags" name)
  in
  let* label = text ~max:40 "label" in
  let* description = text ~max:300 "description" in
  let required = member "required" json = Some (`Bool true) in
  let choices () =
    match member "choices" json with
    | Some (`List cs) ->
        let cs = List.filter_map (fun c -> trimmed (Some c)) cs |> uniq String.lowercase_ascii in
        if List.length cs >= 2 && List.length cs <= 12 then Ok cs
        else Error (Printf.sprintf "field %S: a choice needs 2 to 12 choices" name)
    | _ -> Error (Printf.sprintf "field %S: a choice needs its choices" name)
  in
  let* kind =
    match trimmed (member "kind" json) with
    | Some "text" -> Ok Text
    | Some "number" -> Ok Number
    | Some "date" -> Ok Date
    | Some "amount" -> Ok Amount
    | Some "entities" -> Ok Entities
    | Some "choice" -> Result.map (fun cs -> Choice cs) (choices ())
    | Some "yes_no" -> Ok Yes_no
    | Some "list" -> Ok List
    | Some k -> Error (Printf.sprintf "field %S: no kind %S" name k)
    | None -> Error (Printf.sprintf "field %S: its kind is missing" name)
  in
  Ok { name; label; kind; description; required }

(* --- Asking the model --- *)

let example = function
  | Text -> {|"..."|}
  | Number -> "0"
  | Date -> {|{"date":"YYYY-MM-DD","as_written":"..."}|}
  | Amount -> {|{"value":0,"currency":"USD","as_written":"..."}|}
  | Entities -> {|[{"name":"...","kind":"person"}]|}
  | Choice (c :: _) -> Printf.sprintf "%S" c
  | Choice [] -> {|"..."|}
  | Yes_no -> "true"
  | List -> {|["..."]|}

let reply_example specs =
  let fields = List.map (fun s -> Printf.sprintf "%S:%s" s.name (example s.kind)) specs in
  "{" ^ String.concat "," ({|"fact":"..."|} :: {|"quote":"..."|} :: fields @ [ {|"tags":["..."]|} ]) ^ "}"

let form = function
  | Text -> "text"
  | Number -> "a number"
  | Date ->
      {|{"date": "YYYY-MM-DD", "YYYY-MM" or "YYYY", only as precise as the text is; "as_written": the words the text uses}|}
  | Amount ->
      {|{"value": a number; "currency": its ISO code, e.g. "USD", or "" if the text doesn't say; "as_written": the words the text uses}|}
  | Entities -> {|a list of {"name": ..., "kind": "person", "organization", "place" or "other"}|}
  | Choice cs -> "one of " ^ String.concat ", " (List.map (Printf.sprintf "%S") cs)
  | Yes_no -> "true or false"
  | List -> "a list of short texts"

let field_lines specs =
  let line s =
    Printf.sprintf "- %S (%s): %s%s" s.name (form s.kind) s.description
      (if s.required then "" else " Leave it out if the text doesn't say.")
  in
  String.concat "\n" (List.map line specs)

(* --- Reading the model's values --- *)

let valid_iso s =
  let digits a b = String.for_all (function '0' .. '9' -> true | _ -> false) (String.sub s a b) in
  let int a b = int_of_string (String.sub s a b) in
  match String.length s with
  | 4 -> digits 0 4
  | 7 -> digits 0 4 && s.[4] = '-' && digits 5 2 && int 5 2 >= 1 && int 5 2 <= 12
  | 10 ->
      digits 0 4 && s.[4] = '-' && digits 5 2 && s.[7] = '-' && digits 8 2
      && int 5 2 >= 1 && int 5 2 <= 12 && int 8 2 >= 1 && int 8 2 <= 31
  | _ -> false

let valid_currency c = c = "" || (String.length c = 3 && String.for_all (function 'A' .. 'Z' -> true | _ -> false) c)

let parse_entity = function
  | `String s when String.trim s <> "" -> Some { entity = String.trim s; entity_kind = "other" }
  | `Assoc _ as e ->
      trimmed (member "name" e)
      |> Option.map (fun entity ->
             let k = Option.value ~default:"other" (trimmed (member "kind" e)) |> String.lowercase_ascii in
             { entity; entity_kind = (if List.mem k entity_kinds then k else "other") })
  | _ -> None

let parse spec json =
  let present = Some json in
  match spec.kind, json with
  | Text, _ -> trimmed present |> Option.map (fun s -> Text_v (Util.utf8_prefix s 2000))
  | Number, _ -> number present |> Option.map (fun n -> Number_v n)
  | Date, `String s when valid_iso (String.trim s) -> Some (Date_v { iso = String.trim s; as_written = String.trim s })
  | Date, `Assoc _ ->
      (match trimmed (member "date" json) with
       | Some iso when valid_iso iso ->
           let as_written = Option.value ~default:iso (trimmed (member "as_written" json)) in
           Some (Date_v { iso; as_written })
       | _ -> None)
  | Amount, `Assoc _ ->
      let currency = Option.value ~default:"" (trimmed (member "currency" json)) |> String.uppercase_ascii in
      (match number (member "value" json) with
       | Some amount when valid_currency currency ->
           let as_written = Option.value ~default:"" (trimmed (member "as_written" json)) in
           Some (Amount_v { amount; currency; as_written })
       | _ -> None)
  | Entities, `List items ->
      (match uniq (fun e -> String.lowercase_ascii e.entity) (List.filter_map parse_entity items) with
       | [] -> None
       | es -> Some (Entities_v es))
  | Choice choices, `String s ->
      let s = String.lowercase_ascii (String.trim s) in
      List.find_opt (fun c -> String.lowercase_ascii c = s) choices |> Option.map (fun c -> Choice_v c)
  | Yes_no, `Bool b -> Some (Yes_no_v b)
  | Yes_no, `String s ->
      (match String.lowercase_ascii (String.trim s) with
       | "yes" | "true" -> Some (Yes_no_v true)
       | "no" | "false" -> Some (Yes_no_v false)
       | _ -> None)
  | List, `List items ->
      (match uniq String.lowercase_ascii (List.filter_map (fun i -> trimmed (Some i)) items) with
       | [] -> None
       | xs -> Some (List_v xs))
  | List, `String s when String.trim s <> "" -> Some (List_v [ String.trim s ])
  | _ -> None

(* --- Storing: each value tagged with its kind --- *)

let value_to_json = function
  | Text_v s -> `Assoc [ ("k", `String "text"); ("v", `String s) ]
  | Number_v n -> `Assoc [ ("k", `String "number"); ("v", `Float n) ]
  | Date_v { iso; as_written } -> `Assoc [ ("k", `String "date"); ("date", `String iso); ("as_written", `String as_written) ]
  | Amount_v { amount; currency; as_written } ->
      `Assoc
        [ ("k", `String "amount"); ("value", `Float amount); ("currency", `String currency); ("as_written", `String as_written) ]
  | Entities_v es ->
      let e x = `Assoc [ ("name", `String x.entity); ("kind", `String x.entity_kind) ] in
      `Assoc [ ("k", `String "entities"); ("v", `List (List.map e es)) ]
  | Choice_v c -> `Assoc [ ("k", `String "choice"); ("v", `String c) ]
  | Yes_no_v b -> `Assoc [ ("k", `String "yes_no"); ("v", `Bool b) ]
  | List_v xs -> `Assoc [ ("k", `String "list"); ("v", `List (List.map (fun x -> `String x) xs)) ]

let value_of_json json =
  let v = member "v" json in
  match trimmed (member "k" json) with
  | Some "text" -> trimmed v |> Option.map (fun s -> Text_v s)
  | Some "number" -> number v |> Option.map (fun n -> Number_v n)
  | Some "date" ->
      trimmed (member "date" json)
      |> Option.map (fun iso -> Date_v { iso; as_written = Option.value ~default:iso (trimmed (member "as_written" json)) })
  | Some "amount" ->
      number (member "value" json)
      |> Option.map (fun amount ->
             Amount_v
               { amount
               ; currency = Option.value ~default:"" (trimmed (member "currency" json))
               ; as_written = Option.value ~default:"" (trimmed (member "as_written" json))
               })
  | Some "entities" ->
      (match v with
       | Some (`List items) -> Some (Entities_v (List.filter_map parse_entity items))
       | _ -> None)
  | Some "choice" -> trimmed v |> Option.map (fun c -> Choice_v c)
  | Some "yes_no" -> (match v with Some (`Bool b) -> Some (Yes_no_v b) | _ -> None)
  | Some "list" ->
      (match v with
       | Some (`List items) -> Some (List_v (List.filter_map (fun i -> trimmed (Some i)) items))
       | _ -> None)
  | _ -> None

let values_to_json values = `Assoc (List.map (fun (k, v) -> (k, value_to_json v)) values)

let values_of_json = function
  | `Assoc kv -> List.filter_map (fun (k, v) -> Option.map (fun v -> (k, v)) (value_of_json v)) kv
  | _ -> []

(* --- Showing --- *)

let months =
  [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October";
     "November"; "December" |]

let show_date iso =
  let month () = months.(int_of_string (String.sub iso 5 2) - 1) in
  match String.length iso with
  | 7 -> Printf.sprintf "%s %s" (month ()) (String.sub iso 0 4)
  | 10 -> Printf.sprintf "%d %s %s" (int_of_string (String.sub iso 8 2)) (month ()) (String.sub iso 0 4)
  | _ -> iso

(* "1234567" -> "1,234,567" *)
let group_thousands digits =
  let n = String.length digits in
  String.to_seq digits
  |> Seq.mapi (fun i c -> if i > 0 && (n - i) mod 3 = 0 then [ ','; c ] else [ c ])
  |> Seq.flat_map List.to_seq
  |> String.of_seq

(* 1234567.5 -> "1,234,567.50"; a whole sum without decimals *)
let show_sum n =
  let digits = if Float.is_integer n then Printf.sprintf "%.0f" (Float.abs n) else Printf.sprintf "%.2f" (Float.abs n) in
  let whole, cents =
    match String.index_opt digits '.' with
    | Some i -> (String.sub digits 0 i, String.sub digits i (String.length digits - i))
    | None -> (digits, "")
  in
  (if n < 0. then "-" else "") ^ group_thousands whole ^ cents

let show = function
  | Text_v s -> s
  | Number_v n -> if Float.is_integer n then Printf.sprintf "%.0f" n else Printf.sprintf "%g" n
  | Date_v { iso; _ } -> show_date iso
  | Amount_v { amount; currency; _ } -> String.trim (currency ^ " " ^ show_sum amount)
  | Entities_v es -> String.concat ", " (List.map (fun e -> e.entity) es)
  | Choice_v c -> c
  | Yes_no_v b -> if b then "yes" else "no"
  | List_v xs -> String.concat "; " xs

let index = function
  | Text_v _ -> []
  | Number_v n -> [ ("", Some n) ]
  | Date_v { iso; _ } -> [ (iso, None) ]
  | Amount_v { amount; currency; _ } -> [ (currency, Some amount) ]
  | Entities_v es -> List.map (fun e -> (String.lowercase_ascii e.entity, None)) es
  | Choice_v c -> [ (c, None) ]
  | Yes_no_v b -> [ ((if b then "yes" else "no"), None) ]
  | List_v xs -> List.map (fun x -> (String.lowercase_ascii x, None)) xs

let merge old_v new_v =
  match old_v, new_v with
  | Entities_v a, Entities_v b -> Entities_v (uniq (fun e -> String.lowercase_ascii e.entity) (a @ b))
  | List_v a, List_v b -> List_v (uniq String.lowercase_ascii (a @ b))
  | Text_v a, Text_v b -> if String.length b > String.length a then new_v else old_v
  | Date_v a, Date_v b -> if String.length b.iso > String.length a.iso then new_v else old_v   (* the more precise *)
  | _ -> old_v
