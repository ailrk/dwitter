(* A small HTTP/1.1 server: one request per connection, handled in its own
   fiber. *)

val url_decode : string -> string

(* [body] is read before the handler runs, except on the routes [run]'s
   [streamed] picks: there [body] is "" and the handler pulls the body with
   [read_body], chunk by chunk (each within the request timeout). *)
type request = {
  meth        : string;
  path        : string;
  query       : (string * string) list;
  headers     : (string * string) list;
  body        : string;
  body_length : int;                         (* Content-Length; 0 if none *)
  read_body   : (string -> unit) -> unit;
}

(* MIME type from a path's extension. *)
val content_type   : string -> string
val write_response : ?headers:(string * string) list -> [> Eio.Flow.sink_ty ] Eio.Resource.t -> int -> string -> unit
val write_json     : [> Eio.Flow.sink_ty ] Eio.Resource.t -> int -> string -> unit
val write_redirect : [> Eio.Flow.sink_ty ] Eio.Resource.t -> string -> unit

(* Serve [port] until cancelled.  [streamed meth path]: requests whose body
   the handler reads itself (default: none). *)
val run :
  ?streamed:(string -> string -> bool) ->
  env:Eio_unix.Stdenv.base ->
  sw:Eio.Switch.t ->
  port:int ->
  ([ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t -> request -> unit) ->
  'a
