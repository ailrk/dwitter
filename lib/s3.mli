(* S3 over plain HTTP with SigV4 signing: listing and downloading objects. *)

val list_objects :
  env:Eio_unix.Stdenv.base ->
  base_url:string option ->
  bucket:string ->
  prefix:string ->
  region:String.t ->
  access_key:string ->
  secret_key:string ->
  (string * string) list
val get_object :
  env:Eio_unix.Stdenv.base ->
  base_url:string option ->
  bucket:string ->
  key:string ->
  region:String.t ->
  access_key:string ->
  secret_key:string ->
  dest_path:string ->
  unit
