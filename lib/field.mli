(* A point's fields beyond its core (the claim and its tags): declared by
   its workspace's mode, each of a kind dwitter knows.  The set of fields is
   open, the kinds are closed, so whatever a mode declares can still be
   asked for, checked, shown, and indexed (dates sorted, entities grouped,
   amounts compared) by code that knows nothing of the mode. *)

type kind =
  | Text                      (* a sentence or two *)
  | Number
  | Date                      (* a day, a month or a year *)
  | Amount                    (* a sum of money *)
  | Entities                  (* people, organisations, places *)
  | Choice of string list     (* one of these *)
  | Yes_no
  | List                      (* short texts *)

type spec = {
  name        : string;   (* the key: lower-case, digits, '_'; e.g. "parties" *)
  label       : string;   (* for people: "Parties" *)
  kind        : kind;
  description : string;   (* what to put in it: told to the model *)
  required    : bool;     (* a point without it is not kept *)
}

type entity = { entity : string; entity_kind : string }   (* kind: person, organization, place, other *)

type value =
  | Text_v     of string
  | Number_v   of float
  | Date_v     of { iso : string; as_written : string }   (* iso: YYYY, YYYY-MM or YYYY-MM-DD *)
  | Amount_v   of { amount : float; currency : string; as_written : string }   (* currency: ISO 4217, or "" *)
  | Entities_v of entity list
  | Choice_v   of string
  | Yes_no_v   of bool
  | List_v     of string list

(* How many fields a mode may declare. *)
val max_fields : int

(* --- Specs, as modes hold them --- *)
val spec_to_json : spec -> Yojson.Basic.t
(* Checked: a known kind, a valid name not taken by the core, choices for a
   choice. *)
val spec_of_json : Yojson.Basic.t -> (spec, string) result
val kind_name : kind -> string

(* --- Asking the model --- *)
(* The point object the reply's JSON must hold, as an example
   ({"fact":"...","quote":"...", ..., "tags":["..."]}), and one line per
   field saying what goes in it and in what form. *)
val reply_example : spec list -> string
val field_lines   : spec list -> string

(* A value from the model's reply, checked against its spec; None when it
   is missing, empty or malformed (a bad optional value is dropped, never
   the point). *)
val parse : spec -> Yojson.Basic.t -> value option

(* --- Storing and showing --- *)
val value_to_json : value -> Yojson.Basic.t
(* Stored values carry their kind, so they read back without their spec. *)
val value_of_json : Yojson.Basic.t -> value option
val values_to_json : (string * value) list -> Yojson.Basic.t
val values_of_json : Yojson.Basic.t -> (string * value) list

(* For a person, or a prompt: "March 2021", "USD 1,200", "Acme, Jane Roe", ... *)
val show : value -> string

(* Index keys for grouping and sorting: (key, number). A date's key is its
   ISO form; an amount's its currency, with the sum as the number; an
   entity's its lower-cased name; a choice or yes/no its value; a list's
   each item.  Text and numbers: none, besides a number's number. *)
val index : value -> (string * float option) list

(* Two values of a point merged (the same point found again): lists and
   entities joined, otherwise the newer one if it says more. *)
val merge : value -> value -> value
