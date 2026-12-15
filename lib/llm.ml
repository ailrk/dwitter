(* Client for OpenAI-compatible APIs (/v1/chat/completions):
   Ollama (http://host:11434/v1), vLLM, llama.cpp, LM Studio, hosted providers.

   Only per-call, standard fields are sent: model, messages, temperature,
   stream, response_format, and reasoning_effort when the backend sets it.  Server tuning (context length, reasoning mode,
   repetition penalties) belongs in the server's own configuration. *)

type endpoint = {
  base_url : string;   (* e.g. "http://localhost:11434/v1" *)
  api_key  : string;   (* "" = no Authorization header *)
}

let endpoint (cfg : Types.config) (b : Types.llm_backend) =
  { base_url = b.url; api_key = cfg.llm_api_key }

(* "url,model[,option...]", options being "concurrency=N",
   "reasoning_effort=VALUE", or a bare N (concurrency, the older form). *)
let backend_usage = "url,model[,concurrency=N][,reasoning_effort=VALUE]"

let parse_backend s : (Types.llm_backend, string) result =
  let ( let* ) = Result.bind in
  let positive key value =
    match int_of_string_opt value with
    | Some n when n > 0 -> Ok n
    | _ -> Error (Printf.sprintf "%s must be a positive integer, got %S" key value)
  in
  (* one option applied to the backend so far *)
  let apply_option backend option =
    let* (b : Types.llm_backend) = backend in
    match String.index_opt option '=' with
    | None when option = "" ->
        Ok b
    | None ->
        let* n = positive "concurrency" option in
        Ok { b with concurrency = n }
    | Some i ->
        let key = String.trim (String.sub option 0 i) in
        let value = String.trim (String.sub option (i + 1) (String.length option - i - 1)) in
        (match key with
         | "concurrency" ->
             let* n = positive key value in
             Ok { b with concurrency = n }
         | "reasoning_effort" when value <> "" -> Ok { b with reasoning_effort = Some value }
         | "reasoning_effort" -> Error "reasoning_effort needs a value"
         | _ -> Error (Printf.sprintf "unknown option %S" key))
  in
  let parts =
    String.trim s
    |> String.split_on_char ','
    |> List.map String.trim
  in
  match parts with
  | url :: model :: options when url <> "" && model <> "" ->
      let default = Types.{ url; model; concurrency = 1; reasoning_effort = None } in
      List.fold_left apply_option (Ok default) options
  | _ -> Error "missing url or model"

let headers ep =
  if ep.api_key = "" then [] else [ ("Authorization", "Bearer " ^ ep.api_key) ]

let preview s = Util.clip 200 s

(* The server can't serve any request right now: unreachable, timing out,
   overloaded, or rejecting us (auth / unknown model).  Raised rather than
   returned so the pipeline can back off from the whole backend (circuit
   breaker) instead of failing the task.  Errors specific to one request —
   a 400, an unparseable or truncated reply — stay [Error]. *)
exception Unavailable of string

let () =
  Printexc.register_printer (function
    | Unavailable m -> Some ("LLM backend unavailable: " ^ m)
    | _ -> None)

let unavailable_status s = s >= 500 || List.mem s [ 401; 403; 404; 408; 429 ]

(* Run an HTTP call: per-request HTTP errors become [Error]; everything that
   means "the server isn't usable" (connect/DNS/TLS failure, timeout, 5xx,
   429, auth, unknown model) becomes [Unavailable]. *)
let guard f =
  match f () with
  | v -> v
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception (Http_client.Http_error (status, _) as e) when not (unavailable_status status) ->
    Error (Printexc.to_string e)
  (* the server answered, then the reply broke off: a bad reply for this
     request (counted as an attempt), not an unreachable server *)
  | exception (Http_client.Truncated _ as e) -> Error (Printexc.to_string e)
  | exception exn -> raise (Unavailable (Printexc.to_string exn))

let text_msg (role, content) =
  `Assoc [ ("role", `String role); ("content", `String content) ]

(* OpenAI error bodies: {"error": {"message": ...}} (some servers: a string). *)
let error_message json =
  let open Yojson.Basic.Util in
  let message_of e =
    try e |> member "message" |> to_string with
    | _ -> Yojson.Basic.to_string e
  in
  match member "error" json with
  | `Null -> None
  | `String s -> Some s
  | e -> Some (message_of e)

let chat_path = "/chat/completions"

(* Non-streaming chat; [content] is the full message content (a string, or a
   list of parts for vision). *)
let complete ~env ep ~model messages =
  let body =
    `Assoc
      [ ("model", `String model)
      ; ("messages", `List messages)
      ; ("stream", `Bool false)
      ]
    |> Yojson.Basic.to_string
  in
  let content_of reply =
    let open Yojson.Basic.Util in
    match
      Yojson.Basic.from_string reply
      |> member "choices" |> index 0
      |> member "message" |> member "content" |> to_string
    with
    | content -> Ok content
    | exception exn -> Error (Printf.sprintf "%s\nraw: %s" (Printexc.to_string exn) (preview reply))
  in
  guard (fun () ->
    Http_client.post ~env ~base_url:ep.base_url ~path:chat_path ~headers:(headers ep) ~body
    |> content_of)

(* Vectors for [inputs], in their order: /v1/embeddings, standard fields only
   (model, input). *)
let embed ~env ep ~model inputs =
  let body =
    `Assoc [ ("model", `String model); ("input", `List (List.map (fun s -> `String s) inputs)) ]
    |> Yojson.Basic.to_string
  in
  let vectors_of reply =
    let open Yojson.Basic.Util in
    match
      let rows = Yojson.Basic.from_string reply |> member "data" |> to_list in
      let row r = (r |> member "index" |> to_int, r |> member "embedding" |> to_list |> List.map to_number |> Array.of_list) in
      rows |> List.map row |> List.sort (fun (a, _) (b, _) -> compare a b) |> List.map snd
    with
    | vectors when List.length vectors = List.length inputs -> Ok vectors
    | vectors -> Error (Printf.sprintf "%d vectors for %d texts" (List.length vectors) (List.length inputs))
    | exception exn -> Error (Printf.sprintf "%s\nraw: %s" (Printexc.to_string exn) (preview reply))
  in
  guard (fun () ->
    Http_client.post ~env ~base_url:ep.base_url ~path:"/embeddings" ~headers:(headers ep) ~body
    |> vectors_of)

(* One image + instruction, for vision OCR.  [image_b64] is a base64 PNG. *)
let vision ~env ep ~model ~prompt ~image_b64 =
  let text = `Assoc [ ("type", `String "text"); ("text", `String prompt) ] in
  let image =
    `Assoc
      [ ("type", `String "image_url")
      ; ("image_url", `Assoc [ ("url", `String ("data:image/png;base64," ^ image_b64)) ])
      ]
  in
  let message = `Assoc [ ("role", `String "user"); ("content", `List [ text; image ]) ] in
  complete ~env ep ~model [ message ]

type reply = { text : string; cut_off : bool }

(* Streamed chat constrained to a JSON object (response_format json_object;
   the shape itself is described by the prompt).  [on_token] sees each piece
   of content as it arrives.  The stream is server-sent events:
     data: {"choices":[{"delta":{"content":"..."},"finish_reason":null}]}
     data: [DONE]
   A stream that stops before [DONE]/finish_reason is an error (truncated);
   one the server ends at its output limit is a reply marked [cut_off]. *)
let chat_json ~env ep ?reasoning_effort ~model ~temperature ~verbose ~on_token messages =
  let effort =
    match reasoning_effort with
    | Some e -> [ ("reasoning_effort", `String e) ]   (* standard OpenAI field; "none" turns thinking off *)
    | None -> []
  in
  let body =
    `Assoc
      ([ ("model", `String model)
       ; ("messages", `List (List.map text_msg messages))
       ; ("temperature", `Float temperature)
       ; ("stream", `Bool true)
       ; ("response_format", `Assoc [ ("type", `String "json_object") ])
       ]
       @ effort)
    |> Yojson.Basic.to_string
  in
  let text = Buffer.create 4096 in
  let events = ref 0 in
  let finished = ref false in
  let cut_off = ref false in
  let failure = ref None in
  let log_line line =
    if verbose then Printf.eprintf "[llm] event %d: %s\n%!" !events (Util.clip 123 line)
  in
  (* one choice of an event: its piece of content, and whether it ends *)
  let on_choice choice =
    let open Yojson.Basic.Util in
    (match choice |> member "delta" |> member "content" with
     | `String token ->
         Buffer.add_string text token;
         on_token token
     | _ -> ());
    match choice |> member "finish_reason" with
    | `String "length" ->
        cut_off := true;
        finished := true
    | `String _ ->
        finished := true
    | _ ->
        ()
  in
  let on_event data =
    match Yojson.Basic.from_string data with
    | exception Yojson.Json_error e ->
        Printf.eprintf "[llm] bad event JSON: %s\n  %s\n%!" e (preview data)
    | json ->
        (match error_message json, Yojson.Basic.Util.member "choices" json with
         | Some e, _ -> failure := Some e
         | None, `List (choice :: _) -> on_choice choice
         | None, _ -> ())
  in
  (* SSE: only "data:" lines matter; comments (":") and other fields are skipped *)
  let on_line line =
    if String.starts_with ~prefix:"data:" line then begin
      incr events;
      log_line line;
      let data = String.trim (String.sub line 5 (String.length line - 5)) in
      if data = "[DONE]" then finished := true else on_event data
    end
  in
  let outcome () =
    match !failure with
    | Some e ->
        Error (Printf.sprintf "server error: %s" e)
    | None when not !finished ->
        Error (Printf.sprintf "stream ended early (%d events, %d chars) — truncated" !events (Buffer.length text))
    | None ->
        Ok { text = Buffer.contents text; cut_off = !cut_off }
  in
  guard (fun () ->
    Http_client.post_stream ~env ~base_url:ep.base_url ~path:chat_path ~headers:(headers ep) ~body ~on_line;
    if verbose then
      Printf.eprintf "[llm] stream done: %d events, %d chars\n%!" !events (Buffer.length text);
    outcome ())
