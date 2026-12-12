(* The queue of tasks waiting for a runner, and the order they are served
   in.  [by_doc] is both the task store and the serving order: list
   position = next-to-serve.

   Two levels: workspaces take turns first — those not paused — then the
   workspace's own strategy chooses among its docs.  The turns are weighted fair queuing by
   virtual time: each workspace has a clock that a served task moves on by
   1/weight, and the workspace furthest behind goes next.  A workspace
   coming back from idle starts level with the queue's virtual time — the
   clock of the last served — so it can't bank turns while it had nothing
   to run.  Turns are counted in tasks, whatever they cost. *)

open Types
open Util

(* What the queue asks of a workspace, as it chooses. *)
type settings = { weight : int; paused : bool; strategy : strategy }

type t = {
  mutable by_doc : (int * Task.t list) list;
  mutable boosts : (int * Boost.t) list;   (* docs that aren't Normal *)
  parked         : (int, Task.t list) Hashtbl.t;   (* docs set aside, see [park] *)
  workspace_of   : int -> workspace_id;            (* a doc's *)
  settings_of    : workspace_id -> settings;
  doc_workspace  : (int, workspace_id) Hashtbl.t;  (* workspace_of, remembered *)
  clocks         : (workspace_id, float) Hashtbl.t;
  mutable vtime  : float;                          (* the clock of the last served *)
  mutex          : Eio.Mutex.t;
  pushed         : Eio.Condition.t;   (* broadcast whenever tasks are added *)
}

let create ~workspace_of ~settings_of =
  { by_doc = []; boosts = []; parked = Hashtbl.create 8; workspace_of; settings_of;
    doc_workspace = Hashtbl.create 64; clocks = Hashtbl.create 8; vtime = 0.;
    mutex = Eio.Mutex.create (); pushed = Eio.Condition.create () }

let workspace q doc_id = match Hashtbl.find_opt q.doc_workspace doc_id with
  | Some w -> w
  | None -> let w = q.workspace_of doc_id in Hashtbl.replace q.doc_workspace doc_id w; w

(* a workspace's clock, never behind the queue's virtual time *)
let clock q w = Float.max q.vtime (Option.value ~default:0. (Hashtbl.find_opt q.clocks w))

let boost q d = Option.value ~default:Boost.Normal (List.assoc_opt d q.boosts)

(* 0 = Up, 1 = Normal, 2 = Down: lower is served first *)
let tier q d = Boost.to_int (boost q d) + 1

let push_many q doc_id items =
  if items <> [] then
  with_mutex q.mutex (fun () ->
    match List.assoc_opt doc_id q.by_doc with
    | Some tasks ->
      q.by_doc <- List.map (fun (d, ts) -> if d = doc_id then (d, tasks @ items) else (d, ts)) q.by_doc
    | None ->
      let entry = (doc_id, items) in
      if tier q doc_id = 0 then q.by_doc <- entry :: q.by_doc
      else                       q.by_doc <- q.by_doc @ [entry]);
  if items <> [] then Eio.Condition.broadcast q.pushed

let push q doc_id item = push_many q doc_id [item]

(* Every pop takes an [accept] predicate: runners only take tasks they can
   run (LLM tasks on an LLM slot, local tasks on a local runner).  Each
   strategy below only considers docs that have an accepted task, and
   within a doc only accepted tasks. *)

(* Within a doc, the accepted task with the best [Task.stage_priority]. *)
let best_first ~accept tasks =
  let prio t = Task.stage_priority t.Task.kind in
  let bp = List.fold_left (fun m t -> if accept t then min m (prio t) else m) max_int tasks in
  if bp = max_int then None
  else
    let rec take acc = function
      | [] -> None
      | t :: rest when accept t && prio t = bp -> Some (t, List.rev_append acc rest)
      | t :: rest -> take (t :: acc) rest
    in
    take [] tasks

let has ~accept tasks = List.exists accept tasks

(* Replace a doc's task list (dropping the doc when it becomes empty),
   keeping its position. *)
let set_tasks_locked q doc_id remaining =
  q.by_doc <- if remaining = [] then List.remove_assoc doc_id q.by_doc
              else List.map (fun (d, ts) -> if d = doc_id then (d, remaining) else (d, ts)) q.by_doc

(* For Spread: tier-aware round-robin — cycle within the best tier before lower
   tiers; the served doc moves to the back *)
let spread_pop_locked ~accept q =
  let min_t = List.fold_left
    (fun acc (d, ts) -> if has ~accept ts then min acc (tier q d) else acc) 3 q.by_doc in
  if min_t = 3 then None
  else
    let rec scan prefix = function
      | [] -> None
      | (doc_id, tasks) :: rest when tier q doc_id = min_t && has ~accept tasks ->
        (match best_first ~accept tasks with
         | None -> None
         | Some (item, remaining) ->
           q.by_doc <- List.rev_append prefix
             (if remaining = [] then rest else rest @ [(doc_id, remaining)]);
           Some item)
      | entry :: rest -> scan (entry :: prefix) rest
    in
    scan [] q.by_doc

let strategy_pop_locked strategy ~accept q =
  match strategy with

  | Types.Spread -> spread_pop_locked ~accept q

  | Types.Random ->
    let min_t = List.fold_left
      (fun acc (d, ts) -> if has ~accept ts then min acc (tier q d) else acc) 3 q.by_doc in
    if min_t = 3 then None
    else
      let eligible = List.filter (fun (d, ts) -> has ~accept ts && tier q d = min_t) q.by_doc in
      let (doc_id, tasks) = List.nth eligible (Random.int (List.length eligible)) in
      Option.map (fun (item, remaining) -> set_tasks_locked q doc_id remaining; item)
        (best_first ~accept tasks)

  | Types.Synthesis ->
    q.by_doc <- List.stable_sort (fun (da, _) (db, _) ->
      compare (tier q da) (tier q db)) q.by_doc;
    let is_synth t = accept t && (match t.Task.kind with
      | Task.Synthesize _ -> true | _ -> false) in
    (match List.find_map (fun (doc_id, tasks) ->
       Option.map (fun r -> (doc_id, r)) (best_first ~accept:is_synth tasks)) q.by_doc with
     | Some (doc_id, (item, remaining)) -> set_tasks_locked q doc_id remaining; Some item
     | None -> spread_pop_locked ~accept q)

(* The workspace furthest behind among those not paused with an accepted
   task, then its strategy within it; its clock moves on by 1/weight. *)
let try_pop_locked ~accept q =
  let ready = List.sort_uniq compare (List.filter_map (fun (d, ts) ->
      if has ~accept ts then Some (workspace q d) else None) q.by_doc)
    |> List.filter_map (fun w -> let s = q.settings_of w in if s.paused then None else Some (clock q w, w, s)) in
  match List.sort (fun (a, w, _) (b, v, _) -> compare (a, w) (b, v)) ready with
  | [] -> None
  | (at, w, s) :: _ ->
    q.vtime <- at;
    let task = strategy_pop_locked s.strategy ~accept:(fun t -> accept t && workspace q t.Task.doc_id = w) q in
    if task <> None then Hashtbl.replace q.clocks w (at +. 1. /. float_of_int (max 1 s.weight));
    task

(* Settings changed (a workspace resumed): runners waiting look again. *)
let wake q = Eio.Condition.broadcast q.pushed

(* Block until an accepted task is available (woken by pushes). *)
let pop ?(accept = fun _ -> true) q =
  with_mutex q.mutex (fun () ->
    let rec loop () =
      match try_pop_locked ~accept q with
      | Some x -> x
      | None   -> Eio.Condition.await q.pushed q.mutex; loop ()
    in
    loop ())

(* Up also moves the doc to the front (the latest bumped goes first among
   the Up docs), Down to the back. *)
let set_boost q doc_id (b : Boost.t) =
  with_mutex q.mutex (fun () ->
    q.boosts <- List.remove_assoc doc_id q.boosts;
    if b <> Boost.Normal then q.boosts <- (doc_id, b) :: q.boosts;
    match List.assoc_opt doc_id q.by_doc, b with
    | Some tasks, Boost.Up ->
      q.by_doc <- (doc_id, tasks) :: List.remove_assoc doc_id q.by_doc
    | Some tasks, Boost.Down ->
      q.by_doc <- List.remove_assoc doc_id q.by_doc @ [(doc_id, tasks)]
    | _ -> ())

(* Drop every queued task of a doc (it was removed). *)
let remove_doc q doc_id =
  with_mutex q.mutex (fun () ->
    q.by_doc <- List.remove_assoc doc_id q.by_doc;
    Hashtbl.remove q.parked doc_id;
    Hashtbl.remove q.doc_workspace doc_id)

(* Set a doc aside: its queued tasks, plus [tasks], leave the serving
   order until [unpark].  For a doc none of whose tasks can run yet (its
   source file is missing), so its tasks aren't popped and failed one by
   one.  Tasks of a parked doc arriving later (a retry after its backoff)
   still queue normally; if they can't run either, they join it here.
   True when the doc wasn't parked yet. *)
let park q doc_id tasks =
  with_mutex q.mutex (fun () ->
    let queued = Option.value ~default:[] (List.assoc_opt doc_id q.by_doc) in
    q.by_doc <- List.remove_assoc doc_id q.by_doc;
    let first = not (Hashtbl.mem q.parked doc_id) in
    let prev = Option.value ~default:[] (Hashtbl.find_opt q.parked doc_id) in
    Hashtbl.replace q.parked doc_id (prev @ tasks @ queued);
    first)

let unpark q doc_id =
  let tasks = with_mutex q.mutex (fun () ->
    let ts = Option.value ~default:[] (Hashtbl.find_opt q.parked doc_id) in
    Hashtbl.remove q.parked doc_id;
    ts) in
  push_many q doc_id tasks


let bulk_load q items =
  let tbl = Hashtbl.create 128 in
  List.iter (fun (doc_id, task) ->
    let cur = try Hashtbl.find tbl doc_id with Not_found -> [] in
    Hashtbl.replace tbl doc_id (task :: cur)
  ) items;
  with_mutex q.mutex (fun () ->
    q.by_doc <- Hashtbl.fold (fun doc_id tasks acc ->
      (doc_id, List.rev tasks) :: acc) tbl []);
  Eio.Condition.broadcast q.pushed
