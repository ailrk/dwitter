(* A circuit breaker per LLM backend URL: after a few consecutive
   [Llm.Unavailable] errors the backend's runners hold off for a cooldown,
   then one runner probes it; a failed probe doubles the cooldown (up to 5
   minutes).  Any reply at all counts as the server being up. *)

type t

(* [log url message]; [publish]: (url, state) for the admin UI, on every
   change *)
val create :
  urls:string list -> log:(string -> string -> unit) -> publish:((string * string) list -> unit) -> t

val publish : t -> unit

(* May [runner] send to [url] now?  [`Wait d]: ask again in [d] seconds. *)
val admit   : t -> string -> runner:int -> [ `Go | `Wait of float ]
val success : t -> string -> unit
val failure : t -> string -> string -> unit         (* [failure t url reason] *)
val abort   : t -> string -> runner:int -> unit     (* a probe given up without sending it *)
val blocked : t -> string -> runner:int -> bool     (* open, and not [runner]'s probe *)
