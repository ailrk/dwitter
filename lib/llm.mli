(* Client for OpenAI-compatible APIs (chat, vision). *)

type endpoint = { base_url : string; api_key : string; }
exception Unavailable of string

val endpoint : Types.config -> Types.llm_backend -> endpoint
val vision :
  env:Eio_unix.Stdenv.base ->
  endpoint ->
  model:string ->
  prompt:string ->
  image_b64:string ->
  (string, string) result
val chat_json :
  env:Eio_unix.Stdenv.base ->
  endpoint ->
  ?reasoning_effort:string ->
  model:string ->
  temperature:float ->
  verbose:bool ->
  on_token:(string -> unit) ->
  (string * string) list ->
  (string, string) result
