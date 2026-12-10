(* S3 over plain HTTP with SigV4 signing: listing, downloading and
   uploading objects. *)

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

(* Upload [src] as [key], only if no object has that key; [sha256] is the
   file's SHA-256 hex.  [`Refused]: S3's answer, described.  Raises if S3
   can't be reached. *)
val put_object :
  env:Eio_unix.Stdenv.base ->
  base_url:string option ->
  bucket:string ->
  key:string ->
  region:String.t ->
  access_key:string ->
  secret_key:string ->
  src:string ->
  sha256:string ->
  [ `Created | `Exists | `Refused of string ]
