(* Publishes queued dweets to each workspace's feed, as the workspace's
   delivery says: one at a time every [interval] seconds, each from the doc
   posted from least recently, so the feed mixes documents (Drip); or a
   doc's all together, once the doc is done (At_once).  [on_post] announces
   a published dweet; [log name tag msg] records it. *)

open Types

let publish ~store ~on_post ~log ~tag (d : dweet) =
  Store.mark_posted store d.id;
  log d.source_doc tag (Printf.sprintf "dweet %d" d.id);
  on_post d

let post_next ~store ~on_post ~log ~tag ~workspace =
  match Store.dequeue_spread store ~workspace with
  | None -> false
  | Some d ->
      publish ~store ~on_post ~log ~tag d;
      true

(* How often the workspaces are looked at: an At_once doc's posts appear
   within this of its being done. *)
let tick = 5.0

let run ~clock ~store ~on_post ~log ~interval =
  (* when each Drip workspace last posted; one first seen waits [interval] *)
  let last_post = Hashtbl.create 8 in
  let post_finished_docs workspace =
    Store.queued_of_done_docs store ~workspace
    |> List.iter (publish ~store ~on_post ~log ~tag:"posted")
  in
  let drip now workspace =
    match Hashtbl.find_opt last_post workspace with
    | None ->
        Hashtbl.replace last_post workspace now
    | Some at when now -. at >= interval ->
        if post_next ~store ~on_post ~log ~tag:"posted" ~workspace then
          Hashtbl.replace last_post workspace now
    | Some _ ->
        ()
  in
  let deliver now (ws : Store.workspace) =
    match ws.ws_delivery with
    | At_once -> post_finished_docs ws.ws_id
    | Drip -> drip now ws.ws_id
  in
  let rec loop () =
    Eio.Time.sleep clock tick;
    let now = Eio.Time.now clock in
    (try List.iter (deliver now) (Store.live_workspaces store) with
     | Eio.Cancel.Cancelled _ as e -> raise e
     | exn -> log "(poster)" "error" (Printexc.to_string exn));
    loop ()
  in
  loop ()
