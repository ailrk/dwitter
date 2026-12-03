type t = {
  interval_s : float;
  burst      : int;
}

let make ?(burst = 1) ~interval_s () =
  { interval_s; burst }

let post_one ~store ~on_post _poster =
  match Store.dequeue_spread store with
  | None -> false
  | Some d ->
    Store.mark_posted store d.id;
    Printf.printf "[poster] force-post from '%s'\n%!" d.source_doc;
    on_post d;
    true

let run ~env ~store ~on_post poster =
  let clock = Eio.Stdenv.clock env in
  let rec loop () =
    Eio.Time.sleep clock poster.interval_s;
    let queued = Store.queued_count store in
    if queued = 0 then
      Printf.printf "[poster] queue empty\n%!"
    else begin
      let posted = ref 0 in
      for _ = 1 to poster.burst do
        match Store.dequeue_spread store with
        | None -> ()
        | Some d ->
          Store.mark_posted store d.id;
          incr posted;
          Printf.printf "[poster] posting from '%s'\n%!" d.source_doc;
          on_post d
      done;
      Printf.printf "[poster] posted %d, %d remaining\n%!"
        !posted (queued - !posted)
    end;
    loop ()
  in
  loop ()
