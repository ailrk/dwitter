(* A small HTTP/1.1 server: one request per connection, handled in its own
   fiber. *)

val url_decode : string -> string

type request = {
  meth    : string;
  path    : string;
  query   : (string * string) list;
  headers : (string * string) list;   (* names lowercased *)
  body    : string;
}

(* MIME type from a path's extension. *)
val content_type : string -> string

val write_response :
  ?headers:(string * string) list -> [> Eio.Flow.sink_ty ] Eio.Resource.t -> int -> string -> unit
val write_json     : [> Eio.Flow.sink_ty ] Eio.Resource.t -> int -> string -> unit
val write_redirect : [> Eio.Flow.sink_ty ] Eio.Resource.t -> string -> unit

(* Serve [port] until cancelled. *)
val run :
  env:Eio_unix.Stdenv.base -> sw:Eio.Switch.t -> port:int ->
  ([ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t -> request -> unit) -> 'a
