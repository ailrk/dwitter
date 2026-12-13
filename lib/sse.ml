(* Server-sent events fan-out.  Each subscriber has a bounded queue drained
   by its own connection fiber.  [broadcast] must never block — it runs on
   pipeline runners, the poster and the status loop — so a subscriber whose
   queue is full (a client that stopped reading) is dropped and its
   connection shut down; browsers' EventSource reconnects on its own. *)

open Types

type event = {
  cursor : Store.Cursor.t option;   (* feed items: the SSE event id *)
  data   : string;
}

type subscriber = {
  queue     : event Eio.Stream.t;
  close     : unit -> unit;
  workspace : workspace_id;         (* it hears its workspace's items only *)
}

type t = {
  mutable subs : subscriber list;
  mutex        : Eio.Mutex.t;
}

let capacity = 64

let create () = { subs = []; mutex = Eio.Mutex.create () }

let subscriber ~close ~workspace = { queue = Eio.Stream.create capacity; close; workspace }

let subscribe t sub = Util.with_mutex t.mutex (fun () -> t.subs <- sub :: t.subs)

let unsubscribe t sub =
  Util.with_mutex t.mutex (fun () -> t.subs <- List.filter (fun other -> other != sub) t.subs)

(* The next event for [sub]: blocks until there is one. *)
let next sub = Eio.Stream.take sub.queue

(* [workspace]: a feed item's, heard by that workspace's subscribers only;
   None (status pings): heard by all. *)
let broadcast ?cursor ?workspace t data =
  let event = { cursor; data } in
  let hears sub = workspace = None || workspace = Some sub.workspace in
  let deliver () =
    let keeping_up, stalled = List.partition (fun sub -> Eio.Stream.length sub.queue < capacity) t.subs in
    (* below capacity, so [add] returns at once *)
    keeping_up
    |> List.filter hears
    |> List.iter (fun sub -> Eio.Stream.add sub.queue event);
    t.subs <- keeping_up;
    stalled
  in
  Util.with_mutex t.mutex deliver
  |> List.iter (fun sub -> sub.close ())
