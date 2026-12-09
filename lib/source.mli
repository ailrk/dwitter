(* Where documents come from: directories, S3 buckets, RSS/Atom feeds. *)

type entry = { id : string; name : string; fingerprint : string; }
type on_disappear = Mirror | Keep
type t = {
  name : string;
  poll_interval : float;
  on_disappear : on_disappear;
  cache_dir : string option;
  settle : bool;
  list_docs : unit -> entry list;
  fetch_doc : entry -> string;
}
type kind = {
  scheme : string;
  usage : string;
  make : env:Eio_unix.Stdenv.base -> string -> (t, string) result;
}
val cache_roots : string list
val usage : unit -> string
val of_spec : env:Eio_unix.Stdenv.base -> string -> (t, string) result
