(* The audit log's writing side; Store keeps it. *)

open Types

type outcome = Done | Refused | Failed

let outcome_name = function Done -> "ok" | Refused -> "refused" | Failed -> "failed"

(* An entry that can't be written is said so on stderr, and what it
   records still happens: a broken log doesn't lock everyone out. *)
let record store ?(who : who option) ?(actor = "") ?workspace ~action ?(target = "") ?(detail = "") outcome =
  let au_actor = match who with Some w -> w.name | None -> actor in
  try
    Store.add_audit store {
      au_id = 0; au_at = Unix.gettimeofday (); au_actor;
      au_actor_id = Option.bind who (fun w -> w.account);
      au_workspace = Option.map (fun w ->
        (w, match Store.get_workspace store w with Some ws -> ws.ws_name | None -> "")) workspace;
      au_action = action; au_target = target; au_outcome = outcome_name outcome; au_detail = detail }
  with Sqlite3.Error e | Failure e ->
    Printf.eprintf "audit: not recorded (%s by %S): %s\n%!" action au_actor e

(* the fields of a request body that name what a change is about *)
let naming = ["name"; "role"; "id"; "user"; "access"; "workspace"; "on"; "visibility"; "weight"; "strategy"; "delivery"]

let error_of body = match Yojson.Basic.from_string body with
  | `Assoc kv -> (match List.assoc_opt "error" kv with Some (`String e) -> Some e | _ -> None)
  | _ -> None
  | exception Yojson.Json_error _ -> None

let record_request store ~who ~(req : Http_server.request) ~fields ~text ~subject answer =
  let target = String.concat " "
      (List.map (fun (k, v) -> k ^ "=" ^ v)
         (List.filter (fun (k, _) -> k <> "workspace") req.query
          @ List.filter (fun (k, _) -> List.mem k naming) fields)
       @ Option.to_list text) in
  let outcome, detail = match answer with
    | Some (status, _) when status < 400 -> Done, ""
    | Some (status, body) ->
      (if status = 401 || status = 403 then Refused else Failed),
      Option.value ~default:(Util.utf8_prefix body 300) (error_of body)
    | None -> Failed, "no answer (an internal error)" in
  record store ?who ?workspace:subject ~action:(req.meth ^ " " ^ req.path)
    ~target:(Util.utf8_prefix target 500) ~detail outcome

(* fiber-local, like Http_server.answered: each request sees its own *)
let subject_key : workspace_id option ref Eio.Fiber.key = Eio.Fiber.create_key ()

let about w = Option.iter (fun r -> r := Some w) (Eio.Fiber.get subject_key)

let with_subject f =
  let subject = ref None in
  let r = Eio.Fiber.with_binding subject_key subject f in
  (r, !subject)

let csv entries =
  let cell v =
    let v = if v <> "" && String.contains "=+-@" v.[0] then "'" ^ v else v in
    "\"" ^ String.concat "\"\"" (String.split_on_char '"' v) ^ "\"" in
  let row l = String.concat "," (List.map cell l) ^ "\r\n" in
  row ["id"; "at"; "actor"; "workspace"; "action"; "target"; "outcome"; "detail"]
  ^ String.concat "" (List.map (fun (e : Store.audit_entry) ->
      row [string_of_int e.au_id; Util.iso8601 e.au_at; e.au_actor;
           (match e.au_workspace with Some (WorkspaceId n, name) -> Printf.sprintf "%d %s" n name | None -> "");
           e.au_action; e.au_target; e.au_outcome; e.au_detail]) entries)
