let embed ~env ~base_url ~model text =
  let payload = `Assoc [
    ("model",  `String model);
    ("prompt", `String text);
  ] |> Yojson.Basic.to_string
  in
  match Http_client.post ~env ~base_url ~path:"/api/embeddings" ~headers:[] ~body:payload with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn -> Error (Printexc.to_string exn)
  | response ->
    (try
      let open Yojson.Basic.Util in
      let vec = Yojson.Basic.from_string response
        |> member "embedding"
        |> to_list
        |> List.map to_float
      in
      Ok vec
    with exn ->
      let raw = if String.length response > 200 then String.sub response 0 200 else response in
      Error (Printf.sprintf "%s\nraw: %s" (Printexc.to_string exn) raw))

type generate_opts = {
  model  : string;
  prompt : string;
  images : string list;
  stream : bool;
}

let default_generate_opts ~model ~prompt = {
  model;
  prompt;
  images = [];
  stream = false;
}

let generate ~env ~base_url opts =
  let payload = `Assoc [
    ("model",  `String opts.model);
    ("prompt", `String opts.prompt);
    ("images", `List (List.map (fun s -> `String s) opts.images));
    ("stream", `Bool opts.stream);
  ] |> Yojson.Basic.to_string
  in
  match Http_client.post ~env ~base_url ~path:"/api/generate" ~headers:[] ~body:payload with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn -> Error (Printexc.to_string exn)
  | text ->
    try
      let json = Yojson.Basic.from_string text in
      Ok Yojson.Basic.Util.(json |> member "response" |> to_string)
    with exn -> Error (Printf.sprintf "%s\nraw: %s" (Printexc.to_string exn) text)

(* chat without schema enforcement — for free-form text responses *)
let chat ~env ~base_url ~model messages =
  let make_msg role content =
    `Assoc [("role", `String role); ("content", `String content)]
  in
  let payload = `Assoc [
    ("model",    `String model);
    ("messages", `List (List.map (fun (r, c) -> make_msg r c) messages));
    ("stream",   `Bool false);
  ] |> Yojson.Basic.to_string
  in
  match Http_client.post ~env ~base_url ~path:"/api/chat" ~headers:[] ~body:payload with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn -> Error (Printexc.to_string exn)
  | text ->
    try
      let json = Yojson.Basic.from_string text in
      Ok Yojson.Basic.Util.(json |> member "message" |> member "content" |> to_string)
    with exn -> Error (Printf.sprintf "%s\nraw: %s" (Printexc.to_string exn) text)

(* chat with JSON output, streamed.
   on_token is called for each token as it arrives — use for progress display.
   verbose logs every raw line received from Ollama to stderr for debugging.
   format:"json" tells Ollama to constrain output to valid JSON; the actual
   structure is enforced by the prompt text rather than a GBNF schema.
   think:false disables Qwen3 reasoning mode; other models ignore it. *)
let chat_json ~env ~base_url ~model ~temperature ~verbose ~on_token messages =
  let make_msg role content =
    `Assoc [("role", `String role); ("content", `String content)]
  in
  let payload = `Assoc [
    ("model",    `String model);
    ("messages", `List (List.map (fun (r, c) -> make_msg r c) messages));
    ("stream",   `Bool true);
    ("format",   `String "json");
    ("think",    `Bool false);
    ("options",  `Assoc [
      ("temperature",   `Float temperature);
      ("num_ctx",       `Int 8192);
      ("num_predict",   `Int (-1));
      ("repeat_penalty", `Float 1.3);
      ("repeat_last_n",  `Int 128);
    ]);
  ] |> Yojson.Basic.to_string
  in
  let buf = Buffer.create 4096 in
  let line_count = ref 0 in
  let saw_done   = ref false in
  let stream_err = ref None in
  let on_line line =
    incr line_count;
    if verbose then
      Printf.eprintf "[ollama] line %d: %s\n%!" !line_count
        (if String.length line > 120 then String.sub line 0 120 ^ "..." else line);
    (try
      let open Yojson.Basic.Util in
      let json  = Yojson.Basic.from_string line in
      match json |> member "error" with
      | `String e -> stream_err := Some e
      | _ ->
      let done_ = json |> member "done" |> to_bool in
      if done_ then saw_done := true
      else begin
        let tok = json |> member "message" |> member "content" |> to_string in
        Buffer.add_string buf tok;
        on_token tok
      end
    with
    | Yojson.Json_error msg ->
      Printf.eprintf "[ollama] JSON parse error: %s\n  line: %s\n%!" msg
        (if String.length line > 120 then String.sub line 0 120 ^ "..." else line)
    | exn ->
      Printf.eprintf "[ollama] on_line exception: %s\n  line: %s\n%!"
        (Printexc.to_string exn)
        (if String.length line > 120 then String.sub line 0 120 ^ "..." else line))
  in
  (match Http_client.post_stream ~env ~base_url ~path:"/api/chat" ~headers:[]
           ~body:payload ~on_line with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn -> Error (Printexc.to_string exn)
  | () ->
    if verbose then
      Printf.eprintf "[ollama] stream done: %d lines, buf=%d chars\n%!"
        !line_count (Buffer.length buf);
    match !stream_err with
    | Some e -> Error (Printf.sprintf "ollama: %s" e)
    | None when not !saw_done ->
      Error (Printf.sprintf "stream ended without done (%d lines, %d chars) — truncated"
               !line_count (Buffer.length buf))
    | None -> Ok (Buffer.contents buf))
