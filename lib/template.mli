(* A workspace's template: what its pipeline is told to look for in a
   document, and how to write its posts and syntheses.  It holds
   instructions only; Generate adds the parts it relies on (staying in the
   text, the reply's format, the diagram and math rules), so no edit can
   break reading the model's replies.

   Every save is a new version, and each point, post and synthesis records
   the version it was made with.  A workspace that never saved one has the
   research preset, version 0. *)

open Types

type t = {
  version   : int;
  preset    : string;   (* the preset it started from *)
  compile   : string;   (* which points to take from a document *)
  post      : string;   (* how to write a post from a point *)
  synthesis : string;   (* how to write a synthesis across points *)
}

(* A starting point: research (dwitter's own), litigation, due diligence,
   contract review, accounting. *)
type preset = {
  id      : string;
  name    : string;
  about   : string;   (* one line: who it is for *)
  initial : t;        (* its instructions, as version 0 *)
}

val presets : preset list
val find_preset : string -> preset option

(* The research preset, version 0: a workspace's until it saves its own. *)
val default : t

(* Its instructions differ from its preset's own. *)
val edited : t -> bool

(* The workspace's current template. *)
val current : Store.t -> workspace_id -> t

(* Saved as the workspace's next version; refused if [preset] is unknown or
   an instruction is empty or over [max_chars]. *)
val save :
  Store.t -> workspace_id -> by:string -> preset:string -> compile:string -> post:string -> synthesis:string ->
  (t, string) result

val max_chars : int
