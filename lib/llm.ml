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
  let positive k v = match int_of_string_opt v with
    | Some n when n > 0 -> Ok n
    | _ -> Error (Printf.sprintf "%s must be a positive integer, got %S" k v)
  in
  match List.map String.trim (String.split_on_char ',' (String.trim s)) with
  | url :: model :: opts when url <> "" && model <> "" ->
    List.fold_left (fun acc opt ->
      let* (b : Types.llm_backend) = acc in
      match String.index_opt opt '=' with
      | None when opt = "" -> Ok b
      | None -> let* n = positive "concurrency" opt in Ok { b with concurrency = n }
      | Some i ->
        let k = String.trim (String.sub opt 0 i)
        and v = String.trim (String.sub opt (i + 1) (String.length opt - i - 1)) in
        match k with
        | "concurrency"      -> let* n = positive k v in Ok { b with concurrency = n }
        | "reasoning_effort" when v <> "" -> Ok { b with reasoning_effort = Some v }
        | "reasoning_effort" -> Error "reasoning_effort needs a value"
        | _ -> Error (Printf.sprintf "unknown option %S" k))
      (Ok Types.{ url; model; concurrency = 1; reasoning_effort = None }) opts
  | _ -> Error "missing url or model"

let headers ep =
  if ep.api_key = "" then [] else [("Authorization", "Bearer " ^ ep.api_key)]

let preview s = Util.clip 200 s

(* The server can't serve any request right now: unreachable, timing out,
   overloaded, or rejecting us (auth / unknown model).  Raised rather than
   returned so the pipeline can back off from the whole backend (circuit
   breaker) instead of failing the task.  Errors specific to one request —
   a 400, an unparseable or truncated reply — stay [Error]. *)
exception Unavailable of string

let () = Printexc.register_printer (function
  | Unavailable m -> Some ("LLM backend unavailable: " ^ m)
  | _ -> None)

let unavailable_status s =
  s >= 500 || List.mem s [401; 403; 404; 408; 429]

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
  `Assoc [("role", `String role); ("content", `String content)]

(* OpenAI error bodies: {"error": {"message": ...}} (some servers: a string). *)
let error_message json =
  let open Yojson.Basic.Util in
  match member "error" json with
  | `Null -> None
  | `String s -> Some s
  | e -> Some (try e |> member "message" |> to_string with _ -> Yojson.Basic.to_string e)

(* Non-streaming chat; [content] is the full message content (a string, or a
   list of parts for vision). *)
let complete ~env ep ~model messages =
  let body = `Assoc [
    ("model",    `String model);
    ("messages", `List messages);
    ("stream",   `Bool false);
  ] |> Yojson.Basic.to_string in
  guard (fun () ->
    let resp = Http_client.post ~env ~base_url:ep.base_url ~path:"/chat/completions"
                 ~headers:(headers ep) ~body in
    let open Yojson.Basic.Util in
    try
      Ok (Yojson.Basic.from_string resp |> member "choices" |> index 0
          |> member "message" |> member "content" |> to_string)
    with exn ->
      Error (Printf.sprintf "%s\nraw: %s" (Printexc.to_string exn) (preview resp)))

(* One image + instruction, for vision OCR.  [image_b64] is a base64 PNG. *)
let vision ~env ep ~model ~prompt ~image_b64 =
  complete ~env ep ~model [
    `Assoc [
      ("role", `String "user");
      ("content", `List [
        `Assoc [("type", `String "text"); ("text", `String prompt)];
        `Assoc [("type", `String "image_url");
                ("image_url", `Assoc [("url", `String ("data:image/png;base64," ^ image_b64))])];
      ]);
    ]
  ]

type reply = { text : string; cut_off : bool }

(* Streamed chat constrained to a JSON object (response_format json_object;
   the shape itself is described by the prompt).  [on_token] sees each piece
   of content as it arrives.  The stream is server-sent events:
     data: {"choices":[{"delta":{"content":"..."},"finish_reason":null}]}
     data: [DONE]
   A stream that stops before [DONE]/finish_reason is an error (truncated);
   one the server ends at its output limit is a reply marked [cut_off]. *)
let chat_json ~env ep ?reasoning_effort ~model ~temperature ~verbose ~on_token messages =
  let body = `Assoc ([
    ("model",           `String model);
    ("messages",        `List (List.map text_msg messages));
    ("temperature",     `Float temperature);
    ("stream",          `Bool true);
    ("response_format", `Assoc [("type", `String "json_object")]);
  ] @ (match reasoning_effort with
      | Some e -> [("reasoning_effort", `String e)]   (* standard OpenAI field; e.g. "none" turns thinking off *)
      | None   -> [])
  ) |> Yojson.Basic.to_string in
  let buf      = Buffer.create 4096 in
  let events   = ref 0 in
  let finished = ref false in
  let cut_off  = ref false in
  let failure  = ref None in
  let log_line l =
    if verbose then Printf.eprintf "[llm] event %d: %s\n%!" !events
        (if String.length l > 120 then String.sub l 0 120 ^ "..." else l) in
  let on_line line =
    (* SSE: only "data:" lines matter; comments (":") and other fields are skipped *)
    if String.length line >= 5 && String.sub line 0 5 = "data:" then begin
      incr events;
      log_line line;
      let data = String.trim (String.sub line 5 (String.length line - 5)) in
      if data = "[DONE]" then finished := true
      else
        match Yojson.Basic.from_string data with
        | exception Yojson.Json_error e ->
          Printf.eprintf "[llm] bad event JSON: %s\n  %s\n%!" e (preview data)
        | json ->
          match error_message json with
          | Some e -> failure := Some e
          | None ->
            let open Yojson.Basic.Util in
            match json |> member "choices" with
            | `List (choice :: _) ->
              (match choice |> member "delta" |> member "content" with
               | `String tok -> Buffer.add_string buf tok; on_token tok
               | _ -> ());
              (match choice |> member "finish_reason" with
               | `String "length" -> cut_off := true; finished := true
               | `String _ -> finished := true
               | _ -> ())
            | _ -> ()
    end
  in
  guard (fun () ->
    Http_client.post_stream ~env ~base_url:ep.base_url ~path:"/chat/completions"
      ~headers:(headers ep) ~body ~on_line;
    if verbose then
      Printf.eprintf "[llm] stream done: %d events, %d chars\n%!" !events (Buffer.length buf);
    match !failure with
    | Some e -> Error (Printf.sprintf "server error: %s" e)
    | None when not !finished ->
      Error (Printf.sprintf "stream ended early (%d events, %d chars) — truncated"
               !events (Buffer.length buf))
    | None -> Ok { text = Buffer.contents buf; cut_off = !cut_off })
