open Dwitter

let getenv key default =
  match Sys.getenv_opt key with
  | Some v when String.length v > 0 -> v
  | _ -> default

(* Defaults from env vars — evaluated before Arg.parse so CLI overrides them *)
let port_ref               = ref (int_of_string (getenv "DWITTER_PORT" "8080"))
let db_ref                 = ref (getenv "DWITTER_DB" "dwitter.db")
let embed_model_ref        = ref (getenv "DWITTER_EMBED_MODEL" "nomic-embed-text")
let ocr_model_ref          = ref (getenv "DWITTER_OCR_MODEL" "glm-ocr:latest")
let local_concurrency_ref  = ref (int_of_string (getenv "DWITTER_LOCAL_CONCURRENCY" "2"))
let watch_dir_ref          = ref (getenv "DWITTER_WATCH_DIR" "_cache/docs")
let s3_bucket_ref          = ref (getenv "DWITTER_S3_BUCKET" "")
let s3_prefix_ref          = ref (getenv "DWITTER_S3_PREFIX" "")
let s3_url_ref             = ref (getenv "DWITTER_S3_URL"
                                   (getenv "AWS_ENDPOINT_URL" ""))
let s3_region_ref          = ref (getenv "DWITTER_S3_REGION"
                                   (getenv "AWS_DEFAULT_REGION" "us-east-1"))
let admin_password_ref     = ref (getenv "DWITTER_ADMIN_PASSWORD" "")
let api_tokens_file_ref    = ref (getenv "DWITTER_API_TOKENS_FILE" "")
let web_dir_ref            = ref (getenv "DWITTER_WEB_DIR" "js/dist")
let debug_path_ref         = ref ""
let paused_ref             = ref false
let serve_ref              = ref (getenv "DWITTER_SERVE" "" <> "")
let llm_backends_ref       = ref ([] : Types.llm_backend list)

let compile_prompt_file    = ref ""
let dweet_prompt_file      = ref ""
let synthesize_prompt_file = ref ""

let read_prompt_file path default =
  if path = "" then default
  else
    match (try Some (open_in path) with Sys_error _ -> None) with
    | None -> Printf.eprintf "Warning: cannot open prompt file %s\n%!" path; default
    | Some ic ->
      let n = in_channel_length ic in
      let s = Bytes.create n in
      really_input ic s 0 n;
      close_in ic;
      String.trim (Bytes.to_string s)

(* API tokens for bots: one per line; blank lines and "#" comments ignored
   (use a comment to note which bot a token belongs to).  A configured file
   that can't be read is fatal: silently running without tokens could leave
   the admin API open. *)
let min_token_length = 32

let read_api_tokens path =
  if path = "" then []
  else
    match In_channel.with_open_text path In_channel.input_lines with
    | exception Sys_error e ->
      Printf.eprintf "Error: cannot read API tokens file: %s\n%!" e; exit 1
    | lines ->
      lines
      |> List.map String.trim
      |> List.filter (fun l -> l <> "" && l.[0] <> '#')
      |> List.filter (fun t ->
           String.length t >= min_token_length
           || (Printf.eprintf "Warning: ignoring API token shorter than %d characters\n%!"
                 min_token_length; false))

let parse_lang_map s =
  try
    Yojson.Basic.from_string s
    |> Yojson.Basic.Util.to_assoc
    |> List.map (fun (k, v) -> (k, Yojson.Basic.Util.to_string v))
  with _ -> []

let lang_map_ref = ref (parse_lang_map (getenv "DWITTER_LANG_MAP" "{}"))

(* "url,model[,option...]", options being "concurrency=N",
   "reasoning_effort=VALUE", or a bare N (concurrency, the older form).
   A backend that can't be parsed is fatal: running with a backend silently
   dropped, or an option silently ignored, is worse than not starting. *)
let backend_usage = "url,model[,concurrency=N][,reasoning_effort=VALUE]"

let parse_llm_backend s =
  let fail msg =
    Printf.eprintf "Error: bad LLM backend %S: %s (expected %s)\n%!" s msg backend_usage;
    exit 1
  in
  let positive k v = match int_of_string_opt v with
    | Some n when n > 0 -> n
    | _ -> fail (Printf.sprintf "%s must be a positive integer, got %S" k v)
  in
  match List.map String.trim (String.split_on_char ',' (String.trim s)) with
  | url :: model :: opts when url <> "" && model <> "" ->
    List.fold_left (fun (b : Types.llm_backend) opt ->
      match String.index_opt opt '=' with
      | None when opt = "" -> b
      | None -> { b with concurrency = positive "concurrency" opt }
      | Some i ->
        let k = String.trim (String.sub opt 0 i)
        and v = String.trim (String.sub opt (i + 1) (String.length opt - i - 1)) in
        match k with
        | "concurrency"      -> { b with concurrency = positive k v }
        | "reasoning_effort" when v <> "" -> { b with reasoning_effort = Some v }
        | "reasoning_effort" -> fail "reasoning_effort needs a value"
        | _ -> fail (Printf.sprintf "unknown option %S" k))
      Types.{ url; model; concurrency = 1; reasoning_effort = None } opts
  | _ -> fail "missing url or model"

let parse_llm_backends s =
  if s = "" then []
  else String.split_on_char ';' s
       |> List.filter (fun e -> String.trim e <> "")
       |> List.map parse_llm_backend

let flag name spec doc = (name, spec, doc)

let () = Arg.parse [
  flag "--port"             (Arg.Int    (fun v -> port_ref            := v)) " HTTP port [DWITTER_PORT, default 8080]";
  flag "--db"               (Arg.String (fun v -> db_ref              := v)) " SQLite DB path [DWITTER_DB, default _cache/dwitter.db]";
  flag "--watch-dir"        (Arg.String (fun v -> watch_dir_ref       := v)) " Local PDF directory [DWITTER_WATCH_DIR, default _cache/docs]";
  flag "--web-dir"          (Arg.String (fun v -> web_dir_ref         := v)) " Static files directory [DWITTER_WEB_DIR, default js/dist]";
  flag "--admin-password"   (Arg.String (fun v -> admin_password_ref  := v)) " Admin password [DWITTER_ADMIN_PASSWORD]";
  flag "--api-tokens-file"  (Arg.String (fun v -> api_tokens_file_ref := v)) " File of bearer tokens for bots, one per line [DWITTER_API_TOKENS_FILE]";
  flag "--embed-model"      (Arg.String (fun v -> embed_model_ref     := v)) " Embed model [DWITTER_EMBED_MODEL, default nomic-embed-text]";
  flag "--ocr-model"        (Arg.String (fun v -> ocr_model_ref       := v)) " Vision model for scanned PDFs [DWITTER_OCR_MODEL, default glm-ocr:latest]";
  flag "--local-concurrency" (Arg.Int   (fun v -> local_concurrency_ref := v)) " Parallel non-LLM tasks: text extraction, page rendering [DWITTER_LOCAL_CONCURRENCY, default 2]";
  flag "--llm-backend"      (Arg.String (fun v ->
    llm_backends_ref := !llm_backends_ref @ [parse_llm_backend v]))
    (" LLM backend: " ^ backend_usage ^ " (repeatable) [DWITTER_LLM_BACKENDS]");
  flag "--s3-bucket"        (Arg.String (fun v -> s3_bucket_ref       := v)) " S3 bucket, enables S3 mode [DWITTER_S3_BUCKET]";
  flag "--s3-prefix"        (Arg.String (fun v -> s3_prefix_ref       := v)) " S3 key prefix [DWITTER_S3_PREFIX]";
  flag "--s3-url"           (Arg.String (fun v -> s3_url_ref          := v)) " S3 endpoint URL [DWITTER_S3_URL / AWS_ENDPOINT_URL]";
  flag "--s3-region"        (Arg.String (fun v -> s3_region_ref       := v)) " AWS region [DWITTER_S3_REGION / AWS_DEFAULT_REGION, default us-east-1]";
  flag "--compile-prompt"   (Arg.String (fun v -> compile_prompt_file   := v)) " Compile prompt file (overrides built-in)";
  flag "--dweet-prompt"     (Arg.String (fun v -> dweet_prompt_file     := v)) " Dweet prompt file (overrides built-in)";
  flag "--synthesize-prompt"(Arg.String (fun v -> synthesize_prompt_file := v)) " Synthesize prompt file (overrides built-in)";
  flag "--paused"           (Arg.Unit   (fun () -> paused_ref         := true)) " Start with pipeline paused";
  flag "--serve"            (Arg.Unit   (fun () -> serve_ref          := true)) " Serve-only mode: no pipeline [DWITTER_SERVE]";
  flag "--debug"            (Arg.String (fun v -> debug_path_ref      := v)) " Debug a single PDF and exit";
] (fun _ -> ())
  "dwitter [options]\n\
   S3 credentials: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_DEFAULT_REGION"

(* ---- Debug mode ---- *)

let sep label =
  Printf.printf "\n\027[1m── %s ──\027[0m\n%!" label

let fmt_size bytes =
  if bytes < 1_024 then Printf.sprintf "%d B" bytes
  else if bytes < 1_048_576 then Printf.sprintf "%.1f KB" (float bytes /. 1_024.)
  else Printf.sprintf "%.1f MB" (float bytes /. 1_048_576.)

let preview s limit =
  let n = String.length s in
  if n <= limit then s
  else String.sub s 0 (limit - 40)
       ^ Printf.sprintf "\n\027[2m  ... [%d chars omitted] ...\027[0m\n  " (n - limit)
       ^ String.sub s (n - 37) 37

let run_debug ~env ~cfg path =
  Printf.printf "\n\027[1mDWITTER DEBUG — %s\027[0m\n" (Filename.basename path);
  let size = (try (Unix.stat path).st_size with _ -> 0) in
  Printf.printf "path   %s\nsize   %s\nmodel  %s\n%!" path (fmt_size size) cfg.Types.llm_model;

  (* Hash *)
  sep "HASH";
  let hash = Pipeline.hash_file path in
  let (Types.DocHash h) = hash in
  Printf.printf "%s\n%!" h;

  (* Text extraction *)
  sep "TEXT EXTRACTION";
  let store = Store.open_db cfg.Types.db_path in
  let t0 = Unix.gettimeofday () in
  let text, source = match Store.get_doc_text store hash with
    | Some t -> t, "doc_texts cache (skipping extraction)"
    | None   ->
      let dir = Ocr.make_work_dir ~env hash in
      let t   = Ocr.extract_text ~env ~pdf_path:path ~out_dir:dir in
      t, "extracted now"
  in
  let elapsed = Unix.gettimeofday () -. t0 in
  Printf.printf "source  %s\nlength  %d chars  (%.2fs)\nmethod  %s\n\n"
    source (String.length text) elapsed
    (if Ocr.nonws text >= Ocr.min_nonws then "native (text PDF)"
     else "scanned — would need vision OCR");
  Printf.printf "%s\n" (preview text 800);

  (* Chunking *)
  sep "CHUNKING";
  let chunks = Generate.chunk_text text in
  Printf.printf "%d chunks total\n" (List.length chunks);
  List.iteri (fun i c ->
    Printf.printf "  [%d]  %d chars\n" (i + 1) (String.length c)) chunks;

  (* Compile chunk 1 *)
  sep (Printf.sprintf "COMPILE  chunk 1 / %d" (List.length chunks));
  (match chunks with
  | [] -> Printf.printf "no text to compile\n"
  | chunk :: _ ->
    Printf.printf "sending to %s  (temperature=0.0)…\n%!" cfg.Types.llm_model;
    let t1 = Unix.gettimeofday () in
    let pois = match Generate.compile_chunk ~env ~cfg ~corrections:[] ~lang:"English" chunk with
      | Ok pois -> pois
      | Error e -> Printf.printf "\nCOMPILE FAILED — %s\n" e; []
    in
    Printf.printf "\n%d POIs in %.2fs\n" (List.length pois) (Unix.gettimeofday () -. t1);
    List.iteri (fun i (p : Types.poi) ->
      Printf.printf
        "\n  \027[1mPOI %d\027[0m\n  fact  %s\n  why   %s\n  hook  %s\n  tags  [%s]\n"
        (i + 1) p.Types.fact p.Types.why p.Types.hook
        (String.concat ", " p.Types.tags)
    ) pois;

    (* Generate dweet from POI 1 *)
    sep (Printf.sprintf "GENERATE  POI 1 / %d" (List.length pois));
    (match pois with
    | [] -> Printf.printf "no POIs to generate from\n"
    | poi :: _ ->
      Printf.printf "fact: %s\n\nsending to %s  (temperature=0.6)…\n%!"
        poi.Types.fact cfg.Types.llm_model;
      let t2    = Unix.gettimeofday () in
      let name  = Filename.basename path in
      (match Generate.generate_dweet ~env ~cfg ~source_doc:name ~lang:"English" poi with
      | Error e -> Printf.printf "\nFAILED — %s\n" e
      | Ok d ->
        Printf.printf "\ndone in %.2fs\n\n\027[1m--- dweet ---\027[0m\n%s\n\027[1m--- end ---\027[0m\n\ntags  [%s]\n"
          (Unix.gettimeofday () -. t2)
          d.Types.content
          (String.concat ", " d.Types.tags))
    )
  );
  Printf.printf "\n\027[1m── DEBUG COMPLETE ──\027[0m\n%!"

(* ---- Normal server startup ---- *)

let () = Eio_main.run @@ fun env ->
  Random.self_init ();   (* for the Random scheduling strategy; secrets use /dev/urandom *)
  Eio.Switch.run @@ fun sw ->
  let is_debug = !debug_path_ref <> "" in
  (* Hash the password immediately; store only salt:hash *)
  let hash_password plaintext =
    if plaintext = "" then "" else begin
      let salt = Util.random_hex 16 in
      let hash = Digestif.SHA256.(to_hex (digest_string (salt ^ plaintext))) in
      salt ^ ":" ^ hash
    end
  in
  let admin_password_hash = hash_password !admin_password_ref in
  admin_password_ref := "";

  let llm_backends =
    let from_env = parse_llm_backends (getenv "DWITTER_LLM_BACKENDS" "") in
    let from_cli = !llm_backends_ref in
    match from_env @ from_cli with
    | [] -> Printf.eprintf "Error: no LLM backend configured.\nUse --llm-backend %s or set DWITTER_LLM_BACKENDS.\n%!" backend_usage; exit 1
    | bs -> bs
  in
  List.iter (fun (b : Types.llm_backend) ->
    Printf.printf "LLM: %s  model=%s  concurrency=%d%s\n%!" b.url b.model b.concurrency
      (match b.reasoning_effort with Some e -> "  reasoning_effort=" ^ e | None -> ""))
    llm_backends;
  let first = List.hd llm_backends in
  let cfg = Types.{
    llm_url           = first.url;
    llm_api_key       = getenv "DWITTER_LLM_API_KEY" "";
    ocr_model         = !ocr_model_ref;
    local_concurrency = max 1 !local_concurrency_ref;
    llm_model         = first.model;
    llm_reasoning_effort = first.reasoning_effort;
    embed_model       = !embed_model_ref;
    llm_backends;
    db_path           = !db_ref;
    port              = !port_ref;
    verbose           = is_debug;
    lang_map          = !lang_map_ref;
    compile_prompt    = read_prompt_file !compile_prompt_file    Generate.default_compile_prompt;
    dweet_prompt      = read_prompt_file !dweet_prompt_file      Generate.default_dweet_prompt;
    synthesize_prompt = read_prompt_file !synthesize_prompt_file Generate.default_synthesize_prompt;
    admin_password    = admin_password_hash;
  } in

  let cwd = Eio.Stdenv.cwd env in
  (try Eio.Path.mkdir ~perm:0o755 Eio.Path.(cwd / "_cache")     with _ -> ());
  (try Eio.Path.mkdir ~perm:0o755 Eio.Path.(cwd / "_cache/tmp") with _ -> ());

  if is_debug then begin
    run_debug ~env ~cfg !debug_path_ref;
    exit 0
  end;

  let store             = Store.open_db cfg.db_path in
  let server_store      = Store.open_db cfg.db_path in
  let broker            = Server.make_broker () in
  let paused            = ref !paused_ref in

  let log_mutex   = Eio.Mutex.create () in
  let log_entries = ref ([] : string list) in
  let push_log line =
    Util.with_mutex log_mutex (fun () ->
      let e = line :: !log_entries in
      log_entries := if List.length e > 50 then List.filteri (fun i _ -> i < 50) e else e);
  in
  let get_logs () =
    Util.with_mutex log_mutex (fun () -> let e = List.rev !log_entries in e)
  in
  let strategy_ref    = ref Types.Spread in
  let llm_active_docs = ref [] in
  let filter_cache    = ref None in
  let status_cache    = Server.make_status_cache () in
  let boosts_state =
    ref (Store.get_all_boosts server_store
         |> List.map (fun (id, v) -> (id, if v < 0 then "up" else "down"))) in

  let on_post (d : Types.dweet) =
    Server.broadcast_item broker store ~item_type:"dweet" d.id in
  let on_synthesis (s : Types.synthesis) =
    Server.broadcast_item broker store ~item_type:"synthesis" s.id in

  let ctl = Types.{
    paused; commands = Eio.Stream.create 1024;
    strategy = strategy_ref; llm_active_docs; llm_status = ref [];
  } in

  let poster = Poster.make ~interval_s:60.0 ~burst:1 () in

  if not !serve_ref then begin
    let backend =
      if !s3_bucket_ref <> "" then begin
        let s3_cache = "_cache/s3" in
        (try Eio.Path.mkdir ~perm:0o755 Eio.Path.(cwd / s3_cache) with _ -> ());
        Printf.printf "Backend: s3://%s/%s  (cache %s)\n%!"
          !s3_bucket_ref !s3_prefix_ref s3_cache;
        Backend.s3 ~env ~s3_url:!s3_url_ref ~bucket:!s3_bucket_ref
          ~prefix:!s3_prefix_ref ~region:!s3_region_ref ~cache_dir:s3_cache
      end else begin
        let watch_dir = !watch_dir_ref in
        (try Eio.Path.mkdir ~perm:0o755 Eio.Path.(cwd / watch_dir) with _ -> ());
        Printf.printf "Backend: local  watch_dir=%s\n%!" watch_dir;
        Backend.local ~watch_dir
      end
    in
    Eio.Fiber.fork ~sw (fun () ->
      Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:(fun _ -> ()) ~on_synthesis
        ~sources:[backend] ~log_fn:push_log ctl)
  end else
    Printf.printf "Serve-only mode: pipeline disabled\n%!";

  let post_now () = Poster.post_one ~store ~on_post poster in


  let ctx = Server.{
    store = server_store; broker; filter_cache; status_cache; ctl; boosts_state;
    get_logs; post_now; serve_mode = !serve_ref;
    web_dir = !web_dir_ref; admin_password = cfg.Types.admin_password;
    api_tokens = read_api_tokens !api_tokens_file_ref;
    sessions = Server.Sessions.create ();
  } in

  Eio.Fiber.fork ~sw (fun () ->
    Poster.run ~env ~store ~on_post poster);
  Server.start ~env ~sw ~cfg ctx
