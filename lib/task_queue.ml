(* The queue of tasks waiting for a runner, and the order they are served
   in.  [by_doc] is both the task store and the serving order: list
   position = next-to-serve.

   Two levels: workspaces take turns first — those not paused — then the
   workspace's own strategy chooses among its docs.  The turns are weighted
   fair queuing by virtual time: each workspace has a clock that a served
   task moves on by 1/weight, and the workspace furthest behind goes next.
   A workspace coming back from idle starts level with the queue's virtual
   time — the clock of the last served — so it can't bank turns while it had
   nothing to run.  Turns are counted in tasks, whatever they cost. *)

open Types
open Util

(* What the queue asks of a workspace, as it chooses. *)
type settings = { weight : int; paused : bool; strategy : strategy }

type t = {
  mutable by_doc : (int * Task.t list) list;
  mutable boosts : (int * Boost.t) list;           (* docs that aren't Normal *)
  parked         : (int, Task.t list) Hashtbl.t;   (* docs set aside, see [park] *)
  workspace_of   : int -> workspace_id;            (* a doc's *)
  settings_of    : workspace_id -> settings;
  doc_workspace  : (int, workspace_id) Hashtbl.t;  (* workspace_of, remembered *)
  clocks         : (workspace_id, float) Hashtbl.t;
  mutable vtime  : float;                          (* the clock of the last served *)
  mutex          : Eio.Mutex.t;
  pushed         : Eio.Condition.t;                (* broadcast whenever tasks are added *)
}

let create ~workspace_of ~settings_of =
  { by_doc        = []
  ; boosts        = []
  ; parked        = Hashtbl.create 8
  ; workspace_of
  ; settings_of
  ; doc_workspace = Hashtbl.create 64
  ; clocks        = Hashtbl.create 8
  ; vtime         = 0.
  ; mutex         = Eio.Mutex.create ()
  ; pushed        = Eio.Condition.create ()
  }

(* --- Docs: their workspace and their tier --- *)

let workspace q doc_id =
  match Hashtbl.find_opt q.doc_workspace doc_id with
  | Some w -> w
  | None ->
      let w = q.workspace_of doc_id in
      Hashtbl.replace q.doc_workspace doc_id w;
      w

let boost q doc_id =
  List.assoc_opt doc_id q.boosts
  |> Option.value ~default:Boost.Normal

(* 0 = Up, 1 = Normal, 2 = Down: lower is served first *)
let tier q doc_id = Boost.to_int (boost q doc_id) + 1

(* past the worst tier: no doc has a task to take *)
let no_tier = 3

(* --- Adding --- *)

let push_many q doc_id items =
  let add () =
    match List.assoc_opt doc_id q.by_doc with
    | Some tasks ->
        let append (d, ts) = if d = doc_id then (d, tasks @ items) else (d, ts) in
        q.by_doc <- List.map append q.by_doc
    | None when tier q doc_id = 0 ->
        q.by_doc <- (doc_id, items) :: q.by_doc
    | None ->
        q.by_doc <- q.by_doc @ [ (doc_id, items) ]
  in
  if items <> [] then begin
    with_mutex q.mutex add;
    Eio.Condition.broadcast q.pushed
  end

let push q doc_id item = push_many q doc_id [ item ]

(* At startup: the stored queue, (doc_id, task) in order. *)
let bulk_load q items =
  let by_doc = Hashtbl.create 128 in
  let add (doc_id, task) =
    let queued = Option.value ~default:[] (Hashtbl.find_opt by_doc doc_id) in
    Hashtbl.replace by_doc doc_id (task :: queued)
  in
  List.iter add items;
  let entries = Hashtbl.fold (fun doc_id tasks acc -> (doc_id, List.rev tasks) :: acc) by_doc [] in
  with_mutex q.mutex (fun () -> q.by_doc <- entries);
  Eio.Condition.broadcast q.pushed

(* --- Choosing within a workspace: the strategies ---

   Every pop takes an [accept] predicate: runners only take tasks they can
   run (LLM tasks on an LLM slot, local tasks on a local runner).  Each
   strategy below only considers docs that have an accepted task, and
   within a doc only accepted tasks. *)

let has ~accept tasks = List.exists accept tasks

(* Within a doc, the accepted task with the best [Task.stage_priority],
   and the doc's other tasks. *)
let best_first ~accept tasks =
  let priority (t : Task.t) = Task.stage_priority t.kind in
  let best =
    tasks
    |> List.filter accept
    |> List.fold_left (fun m t -> min m (priority t)) max_int
  in
  let rec take before = function
    | [] -> None
    | t :: rest when accept t && priority t = best -> Some (t, List.rev_append before rest)
    | t :: rest -> take (t :: before) rest
  in
  if best = max_int then None else take [] tasks

(* The best tier among docs with an accepted task; [no_tier] if none. *)
let best_tier ~accept q =
  q.by_doc
  |> List.filter (fun (_, tasks) -> has ~accept tasks)
  |> List.fold_left (fun m (doc_id, _) -> min m (tier q doc_id)) no_tier

(* Replace a doc's tasks, keeping its place (dropping it when none are left). *)
let set_tasks_locked q doc_id remaining =
  let replace (d, ts) = if d = doc_id then (d, remaining) else (d, ts) in
  q.by_doc <-
    if remaining = [] then List.remove_assoc doc_id q.by_doc
    else List.map replace q.by_doc

(* Spread: round-robin within the best tier; the served doc moves to the back. *)
let spread_pop_locked ~accept q =
  let best = best_tier ~accept q in
  let rec scan before = function
    | [] -> None
    | (doc_id, tasks) :: rest when tier q doc_id = best && has ~accept tasks ->
        (match best_first ~accept tasks with
         | None -> None
         | Some (task, remaining) ->
             let after = if remaining = [] then rest else rest @ [ (doc_id, remaining) ] in
             q.by_doc <- List.rev_append before after;
             Some task)
    | entry :: rest -> scan (entry :: before) rest
  in
  if best = no_tier then None else scan [] q.by_doc

(* Random: any doc of the best tier. *)
let random_pop_locked ~accept q =
  let best = best_tier ~accept q in
  let eligible =
    q.by_doc
    |> List.filter (fun (doc_id, tasks) -> has ~accept tasks && tier q doc_id = best)
  in
  let take (doc_id, tasks) =
    best_first ~accept tasks
    |> Option.map (fun (task, remaining) ->
           set_tasks_locked q doc_id remaining;
           task)
  in
  if best = no_tier then None
  else take (List.nth eligible (Random.int (List.length eligible)))

(* Synthesis: syntheses first, best tier first; then Spread. *)
let synthesis_pop_locked ~accept q =
  let is_synthesis (t : Task.t) =
    match t.kind with
    | Task.Synthesize _ -> accept t
    | _ -> false
  in
  let by_tier (a, _) (b, _) = compare (tier q a) (tier q b) in
  q.by_doc <- List.stable_sort by_tier q.by_doc;
  let synthesis_of (doc_id, tasks) =
    best_first ~accept:is_synthesis tasks
    |> Option.map (fun found -> (doc_id, found))
  in
  match List.find_map synthesis_of q.by_doc with
  | Some (doc_id, (task, remaining)) ->
      set_tasks_locked q doc_id remaining;
      Some task
  | None ->
      spread_pop_locked ~accept q

let strategy_pop_locked strategy ~accept q =
  match strategy with
  | Spread -> spread_pop_locked ~accept q
  | Random -> random_pop_locked ~accept q
  | Synthesis -> synthesis_pop_locked ~accept q

(* --- Choosing the workspace: turns by weight --- *)

(* A workspace's clock, never behind the queue's virtual time. *)
let clock q w =
  let own = Option.value ~default:0. (Hashtbl.find_opt q.clocks w) in
  Float.max q.vtime own

(* The workspaces not paused with an accepted task: (clock, workspace,
   settings), the one furthest behind first. *)
let ready_workspaces ~accept q =
  let with_settings w =
    let settings = q.settings_of w in
    if settings.paused then None else Some (clock q w, w, settings)
  in
  let furthest_behind (a, w, _) (b, v, _) = compare (a, w) (b, v) in
  q.by_doc
  |> List.filter (fun (_, tasks) -> has ~accept tasks)
  |> List.map (fun (doc_id, _) -> workspace q doc_id)
  |> List.sort_uniq compare
  |> List.filter_map with_settings
  |> List.sort furthest_behind

(* A trial (the lab) is someone waiting at the screen for what they asked
   for: served before any workspace's turn, its workspace paused or not,
   and taking no turn from it. *)
let trial_pop_locked ~accept q =
  let is_trial (t : Task.t) = Task.is_trial t.kind && accept t in
  let found (doc_id, tasks) = best_first ~accept:is_trial tasks |> Option.map (fun f -> (doc_id, f)) in
  match List.find_map found q.by_doc with
  | Some (doc_id, (task, remaining)) ->
      set_tasks_locked q doc_id remaining;
      Some task
  | None -> None

(* A trial first; else the workspace furthest behind, then its strategy
   within it; its clock moves on by 1/weight. *)
let try_pop_locked ~accept q =
  match trial_pop_locked ~accept q with
  | Some _ as trial -> trial
  | None ->
  match ready_workspaces ~accept q with
  | [] -> None
  | (at, w, settings) :: _ ->
      q.vtime <- at;
      let in_workspace (t : Task.t) = accept t && workspace q t.doc_id = w in
      let task = strategy_pop_locked settings.strategy ~accept:in_workspace q in
      if task <> None then begin
        let step = 1. /. float_of_int (max 1 settings.weight) in
        Hashtbl.replace q.clocks w (at +. step)
      end;
      task

(* Block until an accepted task is available (woken by pushes). *)
let pop ?(accept = fun _ -> true) q =
  let rec wait () =
    match try_pop_locked ~accept q with
    | Some task -> task
    | None ->
        Eio.Condition.await q.pushed q.mutex;
        wait ()
  in
  with_mutex q.mutex wait

(* Settings changed (a workspace resumed): runners waiting look again. *)
let wake q = Eio.Condition.broadcast q.pushed

(* --- Changing a doc's place --- *)

(* Up also moves the doc to the front (the latest bumped goes first among
   the Up docs), Down to the back. *)
let set_boost q doc_id (b : Boost.t) =
  let change () =
    q.boosts <- List.remove_assoc doc_id q.boosts;
    if b <> Boost.Normal then q.boosts <- (doc_id, b) :: q.boosts;
    let others = List.remove_assoc doc_id q.by_doc in
    match List.assoc_opt doc_id q.by_doc, b with
    | Some tasks, Boost.Up -> q.by_doc <- (doc_id, tasks) :: others
    | Some tasks, Boost.Down -> q.by_doc <- others @ [ (doc_id, tasks) ]
    | _ -> ()
  in
  with_mutex q.mutex change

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
  let set_aside () =
    let queued = Option.value ~default:[] (List.assoc_opt doc_id q.by_doc) in
    let already = Option.value ~default:[] (Hashtbl.find_opt q.parked doc_id) in
    let first = not (Hashtbl.mem q.parked doc_id) in
    q.by_doc <- List.remove_assoc doc_id q.by_doc;
    Hashtbl.replace q.parked doc_id (already @ tasks @ queued);
    first
  in
  with_mutex q.mutex set_aside

let unpark q doc_id =
  let take_back () =
    let tasks = Option.value ~default:[] (Hashtbl.find_opt q.parked doc_id) in
    Hashtbl.remove q.parked doc_id;
    tasks
  in
  push_many q doc_id (with_mutex q.mutex take_back)
