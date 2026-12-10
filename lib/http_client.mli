(* A small HTTP/1.1 client (plain and TLS): requests, streamed bodies,
   redirects. *)

(* "http(s)://host[:port]/..." -> (host, port) *)
val parse_base_url : string -> string * int

exception Http_error of int * string
exception Truncated of string

val get :
  env:Eio_unix.Stdenv.base ->
  base_url:string ->
  path:string ->
  headers:(string * string) list ->
  int * string
val get_to_file :
  env:Eio_unix.Stdenv.base ->
  base_url:string ->
  path:string ->
  headers:(string * string) list ->
  dest:string ->
  int * string
val put_file :
  env:Eio_unix.Stdenv.base ->
  base_url:string ->
  path:string ->
  headers:(string * string) list ->
  src:string ->
  int * string
val fetch_url :
  env:Eio_unix.Stdenv.base ->
  ?headers:(string * string) list ->
  ?timeout:float ->
  string ->
  int * (string * string) list * string * string
val post :
  env:Eio_unix.Stdenv.base ->
  base_url:string ->
  path:string ->
  headers:(string * string) list ->
  body:string ->
  string
val post_stream :
  env:Eio_unix.Stdenv.base ->
  base_url:string ->
  path:string ->
  headers:(string * string) list ->
  body:string ->
  on_line:(string -> unit) ->
  unit
