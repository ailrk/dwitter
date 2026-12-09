(* Publishes queued dweets to the feed: [burst] of them every [interval]
   seconds, each from the doc that was posted from least recently, so the
   feed mixes documents.  [on_post] announces a published dweet;
   [log name tag msg] records it. *)

(* Publish the next queued dweet, if any. *)
let post_next ~store ~on_post ~log ~tag =
  match Store.dequeue_spread store with
  | None -> false
  | Some (d : Types.dweet) ->
    Store.mark_posted store d.id;
    log d.source_doc tag (Printf.sprintf "dweet %d" d.id);
    on_post d;
    true

let run ~clock ~store ~on_post ~log ~interval ~burst =
  let rec loop () =
    Eio.Time.sleep clock interval;
    let rec post n = n > 0 && post_next ~store ~on_post ~log ~tag:"posted" && post (n - 1) in
    (try ignore (post burst) with
     | Eio.Cancel.Cancelled _ as e -> raise e
     | exn -> log "(poster)" "error" (Printexc.to_string exn));
    loop ()
  in
  loop ()
