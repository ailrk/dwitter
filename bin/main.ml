open Dwitter

let getenv key default =
  match Sys.getenv_opt key with
  | Some v when String.length v > 0 -> v
  | _ -> default

(* Defaults from env vars — evaluated before Arg.parse so CLI overrides them *)
let port_ref               = ref (int_of_string (getenv "DWITTER_PORT" "8080"))
(* Everything dwitter owns lives under the data dir: the database (unless
   --db says otherwise), docs/ (the default folder source) and the caches
   tmp/, s3/, rss/.  Not the current directory, so where dwitter is started
   from doesn't matter. *)
let default_data_dir =
  match Sys.getenv_opt "XDG_DATA_HOME", Sys.getenv_opt "HOME" with
  | Some d, _ when d <> "" -> Filename.concat d "dwitter"
  | _, Some h when h <> "" -> Filename.concat h ".local/share/dwitter"
  | _ -> ""
let data_dir_ref           = ref (getenv "DWITTER_DATA_DIR" default_data_dir)
let db_ref                 = ref (getenv "DWITTER_DB" "")
let ocr_model_ref          = ref (getenv "DWITTER_OCR_MODEL" "glm-ocr:latest")
let local_concurrency_ref  = ref (int_of_string (getenv "DWITTER_LOCAL_CONCURRENCY" "2"))
(* Document sources, "<kind>:<target>" (see Source).  DWITTER_SOURCES holds
   several separated by ';'; --source adds one each time it is given. *)
let source_specs_ref       = ref (getenv "DWITTER_SOURCES" ""
                                  |> String.split_on_char ';'
                                  |> List.map String.trim
                                  |> List.filter (fun s -> s <> ""))
let owner_password_ref     = ref (getenv "DWITTER_OWNER_PASSWORD" "")
let api_tokens_file_ref    = ref (getenv "DWITTER_API_TOKENS_FILE" "")
let web_dir_ref            = ref (getenv "DWITTER_WEB_DIR" "")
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

(* API tokens for bots: one per line, "<token> [<workspace id> [<access>]]"
   — a token is for one workspace (Default if none is given), with manager,
   editor or reader access (manager if none is given).  Blank lines and "#"
   comments are ignored (use a comment to note which bot a token belongs
   to).  A configured file that can't be read, or a line that can't be
   understood, is fatal: running without the tokens meant could leave the
   API open, or shut a bot out without saying why. *)
let min_token_length = 32

let read_api_tokens path =
  let fail fmt =
    let stop message =
      Printf.eprintf "Error: API tokens file: %s\n%!" message;
      exit 1
    in
    Printf.ksprintf stop fmt
  in
  let parse (n, line) =
    let workspace w =
      match int_of_string_opt w with
      | Some id when id > 0 -> Types.WorkspaceId id
      | _ -> fail "line %d: %S is not a workspace id" n w
    in
    let access a =
      match Types.Access.of_string a with
      | Some a -> a
      | None -> fail "line %d: %S is not manager, editor or reader" n a
    in
    let words = String.split_on_char ' ' line |> List.filter (( <> ) "") in
    match words with
    | [ token ] -> (token, (Types.default_workspace, Types.Access.Manager))
    | [ token; w ] -> (token, (workspace w, Types.Access.Manager))
    | [ token; w; a ] -> (token, (workspace w, access a))
    | _ -> fail "line %d: expected <token> [<workspace id> [<access>]]" n
  in
  let is_entry (_, line) = line <> "" && line.[0] <> '#' in
  let long_enough (token, _) =
    let ok = String.length token >= min_token_length in
    if not ok then
      Printf.eprintf "Warning: ignoring API token shorter than %d characters\n%!" min_token_length;
    ok
  in
  let read lines =
    lines
    |> List.mapi (fun i line -> (i + 1, String.trim line))
    |> List.filter is_entry
    |> List.map parse
    |> List.filter long_enough
  in
  if path = "" then []
  else
    match In_channel.with_open_text path In_channel.input_lines with
    | exception Sys_error e -> fail "%s" e
    | lines -> read lines

let parse_lang_map s =
  try
    Yojson.Basic.from_string s
    |> Yojson.Basic.Util.to_assoc
    |> List.map (fun (k, v) -> (k, Yojson.Basic.Util.to_string v))
  with _ -> []

let lang_map_ref = ref (parse_lang_map (getenv "DWITTER_LANG_MAP" "{}"))

(* A backend that can't be parsed is fatal: running with a backend silently
   dropped, or an option silently ignored, is worse than not starting. *)
let backend_usage = Llm.backend_usage

let parse_llm_backend s =
  match Llm.parse_backend s with
  | Ok b -> b
  | Error msg ->
    Printf.eprintf "Error: bad LLM backend %S: %s (expected %s)\n%!" s msg backend_usage;
    exit 1

let parse_llm_backends s =
  if s = "" then []
  else String.split_on_char ';' s
       |> List.filter (fun e -> String.trim e <> "")
       |> List.map parse_llm_backend

let flag name spec doc = (name, spec, doc)

let () = Arg.parse [
  flag "--port"             (Arg.Int    (fun v -> port_ref            := v)) " HTTP port [DWITTER_PORT, default 8080]";
  flag "--data-dir"         (Arg.String (fun v -> data_dir_ref        := v)) " Where dwitter keeps its database, docs and caches [DWITTER_DATA_DIR, default $XDG_DATA_HOME/dwitter or ~/.local/share/dwitter]";
  flag "--db"               (Arg.String (fun v -> db_ref              := v)) " SQLite DB path [DWITTER_DB, default DATA_DIR/dwitter.db]";
  flag "--source"           (Arg.String (fun v -> source_specs_ref := !source_specs_ref @ [v]))
    " Document source, repeatable, besides each workspace's inbox (Default's: DATA_DIR/docs) [DWITTER_SOURCES, ';'-separated]";
  flag "--web-dir"          (Arg.String (fun v -> web_dir_ref         := v)) " Serve the web UI from this directory instead of the copy built in, to work on it without rebuilding (e.g. js/dist) [DWITTER_WEB_DIR]";
  flag "--owner-password"   (Arg.String (fun v -> owner_password_ref  := v)) " Password of a built-in owner account named owner, stored nowhere; without it, create the owner from /admin [DWITTER_OWNER_PASSWORD]";
  flag "--api-tokens-file"  (Arg.String (fun v -> api_tokens_file_ref := v)) " File of bearer tokens for bots, one per line [DWITTER_API_TOKENS_FILE]";
  flag "--ocr-model"        (Arg.String (fun v -> ocr_model_ref       := v)) " Vision model for scanned PDFs [DWITTER_OCR_MODEL, default glm-ocr:latest]";
  flag "--local-concurrency" (Arg.Int   (fun v -> local_concurrency_ref := v)) " Parallel non-LLM tasks: text extraction, page rendering [DWITTER_LOCAL_CONCURRENCY, default 2]";
  flag "--llm-backend"      (Arg.String (fun v ->
    llm_backends_ref := !llm_backends_ref @ [parse_llm_backend v]))
    (" LLM backend: " ^ backend_usage ^ " (repeatable) [DWITTER_LLM_BACKENDS]");
  flag "--compile-prompt"   (Arg.String (fun v -> compile_prompt_file   := v)) " Compile prompt file (overrides built-in)";
  flag "--dweet-prompt"     (Arg.String (fun v -> dweet_prompt_file     := v)) " Dweet prompt file (overrides built-in)";
  flag "--synthesize-prompt"(Arg.String (fun v -> synthesize_prompt_file := v)) " Synthesize prompt file (overrides built-in)";
  flag "--paused"           (Arg.Unit   (fun () -> paused_ref         := true)) " Start with pipeline paused";
  flag "--serve"            (Arg.Unit   (fun () -> serve_ref          := true)) " Serve-only mode: no pipeline [DWITTER_SERVE]";
  flag "--debug"            (Arg.String (fun v -> debug_path_ref      := v)) " Debug a single PDF and exit";
  flag "--version"          (Arg.Unit   (fun () -> print_endline ("dwitter " ^ Version.version); exit 0)) " Print the version and exit";
] (fun _ -> ())
  ("dwitter [options]\n\
    Sources (--source / DWITTER_SOURCES):\n" ^ Source.usage ())

(* ---- Debug mode ---- *)

let sep label =
  Printf.printf "\n\027[1m── %s ──\027[0m\n%!" label

(* Debug runs on the first configured backend. *)
let run_debug ~env ~cfg path =
  let backend = List.hd cfg.Types.llm_backends in
  Printf.printf "\n\027[1mDWITTER DEBUG — %s\027[0m\n" (Filename.basename path);
  let size = (try (Unix.stat path).st_size with _ -> 0) in
  Printf.printf "path   %s\nsize   %s\nmodel  %s\n%!" path (Util.fmt_size size) backend.Types.model;

  (* Hash *)
  sep "HASH";
  let hash = Watcher.hash_file path in
  let (Types.DocHash h) = hash in
  Printf.printf "%s\n%!" h;

  (* Text extraction *)
  sep "TEXT EXTRACTION";
  let store = Store.open_db cfg.Types.db_path in
  let t0 = Unix.gettimeofday () in
  let text, source = match Store.get_doc_text store hash with
    | Some t -> t, "doc_texts cache (skipping extraction)"
    | None   ->
      let dir = Ocr.make_work_dir ~data_dir:cfg.Types.data_dir hash in
      let t   = Ocr.extract_text ~env ~pdf_path:path ~out_dir:dir in
      t, "extracted now"
  in
  let elapsed = Unix.gettimeofday () -. t0 in
  Printf.printf "source  %s\nlength  %d chars  (%.2fs)\nmethod  %s\n\n"
    source (String.length text) elapsed
    (if Ocr.nonws text >= Ocr.min_nonws then "native (text PDF)"
     else "scanned — would need vision OCR");
  Printf.printf "%s\n" (Util.elide text 800);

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
    Printf.printf "sending to %s  (temperature=0.0)…\n%!" backend.Types.model;
    let t1 = Unix.gettimeofday () in
    let pois = match Generate.compile_chunk ~env ~cfg ~backend ~corrections:[] ~lang:"English" chunk with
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
        poi.Types.fact backend.Types.model;
      let t2    = Unix.gettimeofday () in
      let name  = Filename.basename path in
      (match Generate.generate_dweet ~env ~cfg ~backend ~source_doc:name ~lang:"English" poi with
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

  Printf.printf "dwitter %s\n%!" Version.version;
  let llm_backends =
    let from_env = parse_llm_backends (getenv "DWITTER_LLM_BACKENDS" "") in
    let from_cli = !llm_backends_ref in
    match from_env @ from_cli with
    | [] when !serve_ref -> []   (* serving only: no LLM is used *)
    | [] -> Printf.eprintf "Error: no LLM backend configured.\nUse --llm-backend %s or set DWITTER_LLM_BACKENDS.\n%!" backend_usage; exit 1
    | bs -> bs
  in
  List.iter (fun (b : Types.llm_backend) ->
    Printf.printf "LLM: %s  model=%s  concurrency=%d%s\n%!" b.url b.model b.concurrency
      (match b.reasoning_effort with Some e -> "  reasoning_effort=" ^ e | None -> ""))
    llm_backends;
  let data_dir = match !data_dir_ref with
    | "" -> Printf.eprintf "Error: no data directory: set --data-dir or DWITTER_DATA_DIR (HOME is unset)\n%!"; exit 1
    | d  -> d in
  Util.mkdir_p data_dir;
  Printf.printf "Data: %s\n%!" data_dir;
  let cfg = Types.{
    llm_api_key       = getenv "DWITTER_LLM_API_KEY" "";
    ocr_model         = !ocr_model_ref;
    local_concurrency = max 1 !local_concurrency_ref;
    llm_backends;
    data_dir;
    db_path           = (if !db_ref = "" then Filename.concat data_dir "dwitter.db" else !db_ref);
    port              = !port_ref;
    verbose           = is_debug;
    lang_map          = !lang_map_ref;
    compile_prompt    = read_prompt_file !compile_prompt_file    Generate.default_compile_prompt;
    dweet_prompt      = read_prompt_file !dweet_prompt_file      Generate.default_dweet_prompt;
    synthesize_prompt = read_prompt_file !synthesize_prompt_file Generate.default_synthesize_prompt;
  } in

  (* Without these every PDF would fail, retried and set aside one by one:
     say so once, now. *)
  if not !serve_ref then begin
    match Ocr.missing_tools () with
    | [] -> ()
    | missing ->
      Printf.eprintf "Error: not found on PATH: %s\nInstall %s.\n%!"
        (String.concat ", " (List.map fst missing))
        (String.concat " and " (List.sort_uniq compare (List.map snd missing)));
      exit 1
  end;

  if is_debug then begin
    run_debug ~env ~cfg !debug_path_ref;
    exit 0
  end;

  let store             = Store.open_db cfg.db_path in
  let server_store      = Store.open_db cfg.db_path in
  let broker            = Server.make_broker () in
  let paused            = ref !paused_ref in

  let log_mutex   = Eio.Mutex.create () in
  let log_entries = ref ([] : Types.log_entry list) in
  let push_log line =
    Util.with_mutex log_mutex (fun () ->
      let e = line :: !log_entries in
      log_entries := if List.length e > 50 then List.filteri (fun i _ -> i < 50) e else e);
  in
  let get_logs () =
    Util.with_mutex log_mutex (fun () -> let e = List.rev !log_entries in e)
  in
  let llm_active_docs = ref [] in
  let filter_cache    = ref None in
  let status_cache    = Server.make_status_cache () in

  let on_post (d : Types.dweet) =
    Server.broadcast_item broker store ~item_type:"dweet" d.id in
  let on_synthesis (s : Types.synthesis) =
    Server.broadcast_item broker store ~item_type:"synthesis" s.id in

  let ctl = Types.{
    paused; commands = Eio.Stream.create 1024;
    llm_active_docs; llm_status = ref []; source_status = ref [];
  } in

  if not !serve_ref then begin
    (* A spec that doesn't parse, or two sources with the same name, stop
       startup: watching less than configured must not go unnoticed. *)
    let specs = !source_specs_ref in
    let sources = List.map (fun spec ->
      match Source.of_spec ~env:(env :> Eio_unix.Stdenv.base) ~data_dir:cfg.data_dir spec with
      | Ok src -> src
      | Error e ->
        Printf.eprintf "Error: bad source %S: %s\nSources:\n%s\n%!" spec e (Source.usage ());
        exit 1) specs in
    List.iter (fun (src : Source.t) ->
      if List.length (List.filter (fun (o : Source.t) -> o.name = src.name) sources) > 1 then begin
        Printf.eprintf "Error: source %s is configured twice\n%!" src.name; exit 1 end;
      Printf.printf "Source: %s  (every %.0fs%s)\n%!" src.name src.poll_interval
        (if src.on_disappear = Source.Keep then ", keeps items that leave the listing" else ""))
      sources;
    (* every workspace's inbox, unless a source above is that very folder *)
    let inboxes = List.filter_map (fun (workspace, name) ->
      let inbox = Source.inbox ~data_dir:cfg.data_dir workspace in
      if List.exists (fun (b : Source.t) -> b.workspace = workspace && b.name = inbox.name) sources
      then None
      else begin
        Printf.printf "Inbox of %s: %s\n%!" name (Source.inbox_dir ~data_dir:cfg.data_dir workspace);
        Some inbox
      end) (Store.workspaces store) in
    let sources = inboxes @ sources in
    (* feeds added from the admin UI: one that no longer parses is skipped,
       not fatal — it's data, fixed from the UI *)
    let added = List.filter_map (fun (workspace, name, spec) ->
      if List.exists (fun (b : Source.t) -> b.workspace = workspace && b.name = name) sources then begin
        (* configured now: the command line owns it, the UI can't remove it *)
        Store.remove_source store ~workspace ~name;
        None
      end
      else match Source.of_spec ~env:(env :> Eio_unix.Stdenv.base) ~data_dir:cfg.data_dir spec with
        | Ok src ->
          Printf.printf "Source: %s  (every %.0fs, added from the admin UI)\n%!" src.name src.poll_interval;
          Some { src with workspace }
        | Error e -> Printf.eprintf "Warning: skipping added source %S: %s\n%!" spec e; None)
      (Store.added_sources store) in
    Eio.Fiber.fork ~sw (fun () ->
      Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:(fun _ -> ()) ~on_synthesis
        ~sources:(sources @ added) ~log_fn:push_log ctl)
  end else
    Printf.printf "Serve-only mode: pipeline disabled\n%!";

  let log = Pipeline.log ~log_fn:push_log in
  let post_now workspace = Poster.post_next ~store ~on_post ~log ~tag:"posted now" ~workspace in

  let ctx = Server.{
    store = server_store; broker; filter_cache; status_cache; ctl;
    get_logs; post_now; serve_mode = !serve_ref;
    web_dir = (if !web_dir_ref = "" then None else Some !web_dir_ref);
    auth = Auth.create ~store:server_store ~password:!owner_password_ref
             ~api_tokens:(read_api_tokens !api_tokens_file_ref);
  } in
  owner_password_ref := "";

  Eio.Fiber.fork ~sw (fun () ->
    Poster.run ~clock:(Eio.Stdenv.clock env) ~store ~on_post ~log ~interval:60.0);
  Server.start ~env ~sw ~cfg ctx
