(* A mode: everything that makes a workspace work its way — what its
   pipeline is told to look for in a document, and how it writes.  dwitter's
   plugin system: a mode is plain data (JSON, never code), so it can be
   exported, imported and shared.

   A workspace starts in setup, with no mode: its sources are watched and
   their text extracted, nothing more.  Starting it fixes a copy of a mode
   on it for good, and its pipeline runs.

   A mode holds instructions only; Generate adds the parts it relies on
   (staying in the text, the reply's format, the diagram and math rules). *)

open Types

type instructions = {
  compile   : string;   (* which points to take from a document *)
  post      : string;   (* how to write a post from a point *)
  synthesis : string;   (* how to write a synthesis across points *)
}

(* Where a synthesis takes its points from: the document of the point it
   starts from, or the workspace's other documents (found by meaning). *)
type synthesis_from = This_document | Other_documents

(* The instructions that suit each source: what the lab offers once chosen. *)
val suggested_synthesis : synthesis_from -> string

val from_name    : synthesis_from -> string   (* as "synthesis_from" in the JSON *)
val from_of_name : string -> synthesis_from option

type t = {
  id           : string;   (* a slug: lower-case letters, digits, '-' *)
  name         : string;
  about        : string;   (* one line: who it is for *)
  author       : string;
  version      : string;   (* the mode's own, as its author numbers it *)
  instructions : instructions;
  synthesis_from : synthesis_from;  (* format 1 modes: This_document *)
  fields       : Field.spec list;   (* what a point carries beyond its claim and tags *)
  reject       : string list;       (* phrases it won't have in a claim (as "reject_phrases") *)
}

(* The format this dwitter writes, as "format" in the JSON; it reads this and
   the older ones. *)
val format : int

val max_chars : int   (* per instruction *)

val to_json : t -> Yojson.Basic.t
(* A mode from its JSON, checked: the format, the id, every field. *)
val of_json : Yojson.Basic.t -> (t, string) result
val of_string : string -> (t, string) result   (* a mode's JSON text *)

(* The built-in modes: research (dwitter's own), litigation, due diligence,
   contract review, accounting. *)
val built_in : t list
val research : t

(* Every mode the instance has, built-in first. *)
val library : Store.t -> t list
val find : Store.t -> string -> t option

val is_built_in : string -> bool

(* [mode] into the library: a built-in's id is taken; a saved one is
   replaced only by whoever saved it, or with [any] (the owner). *)
val save   : Store.t -> by:string -> any:bool -> t -> (unit, string) result
(* A saved mode out of it, by whoever saved it or [any]; workspaces started
   with it keep their copy. *)
val delete : Store.t -> by:string -> any:bool -> string -> (unit, string) result

(* The mode a workspace was started with; None: still in setup. *)
val of_workspace : Store.t -> workspace_id -> t option

(* A workspace's mode's fields ([] in setup); kept once read, as its mode
   never changes. *)
val fields_of_workspace : Store.t -> workspace_id -> Field.spec list

(* Fix [mode] on [workspace] for good: refused if it is already started,
   deleted, or unknown. *)
val start : Store.t -> workspace_id -> t -> (unit, string) result
