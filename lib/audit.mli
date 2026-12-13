(* The audit log's writing side: who did what, when, where, and how it went
   (Store keeps it, append-only).  A request's workspace is noted where it
   is checked ([about]) and read back once it is answered ([with_subject]),
   so no list of paths has to know it. *)

open Types

type outcome = Done | Refused | Failed

(* An entry: by [who] (or, not signed in, the name someone gave), about
   [workspace] (None: the instance).  One that can't be written is said so
   on stderr; what it records goes ahead. *)
val record :
  Store.t -> ?who:who -> ?actor:string -> ?workspace:workspace_id -> activity:Activity.t ->
  ?target:string -> ?detail:string -> outcome -> unit

(* A change made by an HTTP request, as [activity] (Activity.logged_request
   says which are), from what it was answered with
   (Http_server.answered): 2xx/3xx done, 401/403 refused, else failed, with
   the error's message.  What it was about: the query, the body's [fields]
   that name things (never a password), or [text] (a flag's, a feed's). *)
val record_request :
  Store.t -> who:who option -> activity:Activity.t -> req:Http_server.request -> fields:(string * string) list ->
  text:string option -> subject:workspace_id option -> (int * string) option -> unit

(* [about w]: the request being handled is about workspace [w]. *)
val about : workspace_id -> unit
(* Run [f], and say which workspace it noted it was about. *)
val with_subject : (unit -> 'a) -> 'a * workspace_id option

(* Entries as CSV; a cell a spreadsheet would run as a formula is
   prefixed with '. *)
val csv : Store.audit_entry list -> string
