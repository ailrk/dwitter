(* A small HTTP/1.1 server: one request per connection, handled in its own
   fiber. *)

val url_decode : string -> string

(* The body is read when the handler asks: whole with [body ()] (at most
   8 MiB, within the request timeout), or streamed with [read_body], chunk
   by chunk (each within the request timeout). *)
type request = {
  meth        : string;
  path        : string;
  query       : (string * string) list;
  headers     : (string * string) list;
  body_length : int;                         (* Content-Length; 0 if none *)
  body        : unit -> string;
  read_body   : (string -> unit) -> unit;
}

(* MIME type from a path's extension. *)
val content_type   : string -> string
(* [answered f]: run [f] (a handler), and say what it answered with —
   (status, body), or None if it wrote nothing through these functions.
   Exceptions from [f] pass through. *)
val answered       : (unit -> unit) -> (int * string) option
val write_response : ?headers:(string * string) list -> [> Eio.Flow.sink_ty ] Eio.Resource.t -> int -> string -> unit
val write_json     : [> Eio.Flow.sink_ty ] Eio.Resource.t -> int -> string -> unit
(* A file as a 200 answer, streamed from disk, never held whole. *)
val write_file     : ?headers:(string * string) list -> [> Eio.Flow.sink_ty ] Eio.Resource.t -> _ Eio.Path.t -> unit
val write_redirect : [> Eio.Flow.sink_ty ] Eio.Resource.t -> string -> unit

(* Serve [port] until cancelled. *)
val run :
  env:Eio_unix.Stdenv.base ->
  sw:Eio.Switch.t ->
  port:int ->
  ([ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t -> request -> unit) ->
  'a
