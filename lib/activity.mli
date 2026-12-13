(* What people do to an instance, each said once: the name the audit log
   files it under, the name a person reads, and whether the log keeps it.

   The log is for what someone may have to answer for: accounts, access,
   workspaces, sources, what is published.  Routine work on the pipeline
   (nudging a document's priority, retrying a task, posting the next item
   now) changes none of that, and stays out of it. *)

type keep =
  | Logged       (* its request is logged, with how it was answered *)
  | Self_logged  (* its handler logs it, saying more than the answer can *)
  | Routine      (* not logged *)

type t = private
  { action : string   (* as the log files it: "POST /api/bump", "sign in" *)
  ; label  : string   (* as a person reads it: "Bumped a document" *)
  ; keep   : keep
  }

(* Logged by their handlers *)
val sign_in       : t
val set_up        : t
val accept_invite : t
val export_audit  : t

(* The activity a request is: as registered, else (an unregistered change)
   logged under its method and path, else (a read) None. *)
val of_request : meth:string -> path:string -> t option

(* What a request's answer should be logged as, if anything. *)
val logged_request : meth:string -> path:string -> t option

(* The label of an action the log holds; an unknown one as it is. *)
val label : string -> string
