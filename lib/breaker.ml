(* A circuit breaker per LLM backend URL.

   Closed: requests flow as usual.  After [threshold] consecutive
   [Llm.Unavailable] errors it opens: the backend's slots are withheld for
   [cooldown] seconds.  Then one runner gets to send a probe — success
   closes the breaker, failure reopens it with the cooldown doubled (up to
   [max_cooldown]).

   Any reply at all (even an unparseable one) counts as the server being up. *)

type backend = {
  mutable fails      : int;
  mutable open_until : float option;
  mutable cooldown   : float;
  mutable prober     : int option;   (* runner holding the half-open probe *)
  mutable reason     : string;
}

type t = {
  backends : (string, backend) Hashtbl.t;
  log      : string -> string -> unit;           (* url -> message *)
  publish  : (string * string) list -> unit;     (* url -> state, for the UI *)
}

let threshold     = 3
let base_cooldown = 10.0
let max_cooldown  = 300.0

let closed () =
  { fails      = 0
  ; open_until = None
  ; cooldown   = base_cooldown
  ; prober     = None
  ; reason     = ""
  }

let create ~urls ~log ~publish =
  let backends = Hashtbl.create 4 in
  List.iter (fun url -> if not (Hashtbl.mem backends url) then Hashtbl.replace backends url (closed ())) urls;
  { backends; log; publish }

(* A backend's state, as the admin UI shows it. *)
let state_of b =
  match b.open_until with
  | None -> "up"
  | Some until ->
      let left = until -. Unix.gettimeofday () in
      if b.prober <> None then "probing"
      else if left > 0. then Printf.sprintf "down, retry in %.0fs: %s" left b.reason
      else "down, probe pending: " ^ b.reason

let snapshot t =
  Hashtbl.fold (fun url b states -> (url, state_of b) :: states) t.backends []
  |> List.sort compare

let publish t = t.publish (snapshot t)

let with_backend t url f =
  match Hashtbl.find_opt t.backends url with
  | Some b -> f b
  | None -> ()

(* May [runner] send a request to [url] now?
   [`Wait d]: ask again in [d] seconds.  Once the cooldown is over, the first
   runner to ask becomes the prober; the rest wait for its result. *)
let admit t url ~runner =
  let after_cooldown b =
    match b.prober with
    | Some r when r = runner -> `Go
    | Some _ -> `Wait 1.0
    | None ->
        b.prober <- Some runner;
        publish t;
        `Go
  in
  match Hashtbl.find_opt t.backends url with
  | None -> `Go
  | Some { open_until = None; _ } -> `Go
  | Some ({ open_until = Some until; _ } as b) ->
      let now = Unix.gettimeofday () in
      if now < until then `Wait (until -. now) else after_cooldown b

let success t url =
  with_backend t url (fun b ->
    let was_open = b.open_until <> None in
    b.fails <- 0;
    b.open_until <- None;
    b.prober <- None;
    b.cooldown <- base_cooldown;
    if was_open then begin
      t.log url "back up, resuming";
      publish t
    end)

let failure t url reason =
  with_backend t url (fun b ->
    let now = Unix.gettimeofday () in
    b.fails <- b.fails + 1;
    b.reason <- reason;
    if b.prober <> None then begin
      (* the probe failed: wait longer *)
      b.prober <- None;
      b.cooldown <- Float.min max_cooldown (b.cooldown *. 2.);
      b.open_until <- Some (now +. b.cooldown);
      t.log url (Printf.sprintf "still down, next probe in %.0fs: %s" b.cooldown reason);
      publish t
    end
    else if b.open_until = None && b.fails >= threshold then begin
      b.open_until <- Some (now +. b.cooldown);
      t.log url (Printf.sprintf "down after %d failures, pausing %.0fs: %s" b.fails b.cooldown reason);
      publish t
    end)

(* [runner] gives up its probe without sending it: let someone else probe. *)
let abort t url ~runner =
  with_backend t url (fun b -> if b.prober = Some runner then b.prober <- None)

(* Should [runner] hold off sending to [url]?  (open, and not its probe) *)
let blocked t url ~runner =
  match Hashtbl.find_opt t.backends url with
  | Some { open_until = Some _; prober; _ } -> prober <> Some runner
  | _ -> false
