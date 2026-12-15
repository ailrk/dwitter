(* Client for OpenAI-compatible APIs (chat, vision). *)

type endpoint = { base_url : string; api_key : string; }
exception Unavailable of string

val endpoint      : Types.config -> Types.llm_backend -> endpoint
val backend_usage : string
val parse_backend : string -> (Types.llm_backend, string) result
val vision :
  env:Eio_unix.Stdenv.base ->
  endpoint ->
  model:string ->
  prompt:string ->
  image_b64:string ->
  (string, string) result
(* Vectors for texts, in their order, from an OpenAI-compatible
   /embeddings.  Not unit length. *)
val embed :
  env:Eio_unix.Stdenv.base ->
  endpoint ->
  model:string ->
  string list ->
  (float array list, string) result

(* A chat reply.  [cut_off]: the server stopped it at its output limit
   (finish_reason "length"), so [text] is incomplete. *)
type reply = { text : string; cut_off : bool }

val chat_json :
  env:Eio_unix.Stdenv.base ->
  endpoint ->
  ?reasoning_effort:string ->
  model:string ->
  temperature:float ->
  verbose:bool ->
  on_token:(string -> unit) ->
  (string * string) list ->
  (reply, string) result
