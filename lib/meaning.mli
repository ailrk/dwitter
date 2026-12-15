(* Points by meaning: their text for an embedding model, vectors, and the
   nearest of them to another.  Pure; where vectors come from (Llm) and
   where they are kept (Store) are not its business. *)

(* What is embedded of a point: its claim, then its text fields. *)
val embed_text : Types.poi -> string

(* A vector scaled to length 1, so a dot product is a cosine similarity. *)
val unit : float array -> float array

(* float32, little-endian: the stored form of a vector. *)
val to_blob   : float array -> string
val of_blob   : string -> float array

(* Points with vectors, searched by brute force: a few thousand points are a
   few milliseconds. *)
type index

val index : (int * int * float array) list -> index   (* (point id, its doc id, unit vector) *)
val size  : index -> int

(* The [k] points nearest to [query] (a unit vector), best first, among those
   [keep] accepts (called with a point's id and its doc id). *)
val nearest : index -> k:int -> keep:(int -> int -> bool) -> float array -> int list
