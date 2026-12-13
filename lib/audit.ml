(* The audit log's writing side; Store keeps it. *)

open Types

type outcome = Done | Refused | Failed

let outcome_name = function
  | Done -> "ok"
  | Refused -> "refused"
  | Failed -> "failed"

(* An entry that can't be written is said so on stderr, and what it
   records still happens: a broken log doesn't lock everyone out. *)
let record store ?(who : who option) ?(actor = "") ?workspace ~(activity : Activity.t) ?(target = "") ?(detail = "") outcome =
  let au_actor =
    match who with
    | Some w -> w.name
    | None -> actor
  in
  let workspace_info w =
    let name =
      match Store.get_workspace store w with
      | Some ws -> ws.ws_name
      | None -> ""
    in
    (w, name)
  in
  let entry : Store.audit_entry =
    { au_id        = 0
    ; au_at        = Unix.gettimeofday ()
    ; au_actor
    ; au_actor_id  = Option.bind who (fun w -> w.account)
    ; au_workspace = Option.map workspace_info workspace
    ; au_action    = activity.action
    ; au_target    = target
    ; au_outcome   = outcome_name outcome
    ; au_detail    = detail
    }
  in
  try Store.add_audit store entry with
  | Sqlite3.Error e | Failure e ->
      Printf.eprintf "audit: not recorded (%s by %S): %s\n%!" activity.action au_actor e

(* the fields of a request body that name what a change is about *)
let naming =
  [ "name"; "role"; "id"; "user"; "access"; "workspace"
  ; "on"; "visibility"; "weight"; "strategy"; "delivery"; "preset"
  ]

(* the message of a JSON error answer: {"error": "..."} *)
let error_of body =
  match Yojson.Basic.from_string body with
  | `Assoc fields ->
      (match List.assoc_opt "error" fields with
       | Some (`String e) -> Some e
       | _ -> None)
  | _ -> None
  | exception Yojson.Json_error _ -> None

(* What an answer says about how the change went: 2xx/3xx done, 401/403
   refused, else failed; with the error's message. *)
let outcome_of answer =
  match answer with
  | Some (status, _) when status < 400 ->
      (Done, "")
  | Some (status, body) ->
      let outcome = if status = 401 || status = 403 then Refused else Failed in
      let detail = Option.value ~default:(Util.utf8_prefix body 300) (error_of body) in
      (outcome, detail)
  | None ->
      (Failed, "no answer (an internal error)")

let record_request store ~who ~activity ~(req : Http_server.request) ~fields ~text ~subject answer =
  let target =
    let kv (k, v) = k ^ "=" ^ v in
    let query_kvs =
      req.query
      |> List.filter (fun (k, _) -> k <> "workspace")
      |> List.map kv
    in
    let field_kvs =
      fields
      |> List.filter (fun (k, _) -> List.mem k naming)
      |> List.map kv
    in
    String.concat " " (query_kvs @ field_kvs @ Option.to_list text)
  in
  let outcome, detail = outcome_of answer in
  record store ?who ?workspace:subject ~activity ~target:(Util.utf8_prefix target 500) ~detail outcome

(* fiber-local, like Http_server.answered: each request sees its own *)
let subject_key : workspace_id option ref Eio.Fiber.key = Eio.Fiber.create_key ()

let about w =
  match Eio.Fiber.get subject_key with
  | Some subject -> subject := Some w
  | None -> ()

let with_subject f =
  let subject = ref None in
  let result = Eio.Fiber.with_binding subject_key subject f in
  (result, !subject)

let csv entries =
  let cell v =
    let v = if v <> "" && String.contains "=+-@" v.[0] then "'" ^ v else v in
    "\"" ^ String.concat "\"\"" (String.split_on_char '"' v) ^ "\""
  in
  let row cells = String.concat "," (List.map cell cells) ^ "\r\n" in
  let workspace_str = function
    | Some (WorkspaceId n, name) -> Printf.sprintf "%d %s" n name
    | None -> ""
  in
  let entry_row (e : Store.audit_entry) =
    row
      [ string_of_int e.au_id
      ; Util.iso8601 e.au_at
      ; e.au_actor
      ; workspace_str e.au_workspace
      ; e.au_action
      ; Activity.label e.au_action
      ; e.au_target
      ; e.au_outcome
      ; e.au_detail
      ]
  in
  let header =
    row [ "id"; "at"; "actor"; "workspace"; "action"; "label"; "target"; "outcome"; "detail" ]
  in
  let body = entries |> List.map entry_row |> String.concat "" in
  header ^ body
