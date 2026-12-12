(* A document source.  [fingerprint] changes whenever the object may have
   changed (local: size + mtime; S3: ETag); the watcher only re-hashes on a
   fingerprint change.  [list_docs] raises if the listing can't be produced —
   an empty list always means "no documents". *)
type entry = {
  id          : string;   (* unique within its source *)
  name        : string;   (* what the doc is called: file name, article title *)
  fingerprint : string;
}

(* What an entry vanishing from the listing means.
   [Mirror]: the listing is the truth (a folder, a bucket) — the entry was
   deleted.  [Keep]: entries age out of the listing (a feed) — nothing was
   deleted, the doc stays. *)
type on_disappear = Mirror | Keep

type t = {
  name          : string;          (* unique among its workspace's sources *)
  workspace     : Types.workspace_id;   (* the workspace its documents belong to *)
  poll_interval : float;           (* seconds between listings *)
  on_disappear  : on_disappear;
  cache_dir     : string option;   (* where it keeps local copies it fetched: files
                                      there are dwitter's to delete once no doc
                                      needs them (None: the files are the user's) *)
  settle        : bool;            (* wait until an entry is unchanged across two
                                      listings before fetching it: for files that
                                      may still be being written (a folder).  S3
                                      objects and feed items appear complete. *)
  list_docs     : unit -> entry list;
  fetch_doc     : entry -> string; (* -> local path; raises on failure *)
  upload        : Types.upload option;   (* None: it takes no uploads (a feed) *)
}

(* A file name an upload may use: one path segment, no hidden file, nothing
   a shell or a file system would trip on. *)
let check_upload_name name =
  if name = "" then Error "empty file name"
  else if String.length name > 200 then Error "file name too long (200 bytes at most)"
  else if name.[0] = '.' then Error "file name can't start with '.'"
  else if String.exists (fun c -> c = '/' || c = '\\' || Char.code c < 32 || c = '\127') name
  then Error "file name can't contain '/', '\\' or control characters"
  else Ok ()

(* Write an upload's [body] to a hidden temp file in [dir] (listings skip
   dotfiles), so it is never seen half-written.  -> (temp file, its SHA-256
   hex).  The caller gives it its name, and removes it. *)
let spool ~dir body =
  let tmp = Filename.concat dir (".upload-" ^ Util.random_hex 6 ^ ".part") in
  match
    Out_channel.with_open_bin tmp (fun oc ->
      let ctx = ref Digestif.SHA256.empty in
      body (fun chunk ->
        Out_channel.output_string oc chunk;
        ctx := Digestif.SHA256.feed_string !ctx chunk);
      Digestif.SHA256.(to_hex (get !ctx)))
  with
  | sha -> tmp, sha
  | exception e -> (try Sys.remove tmp with Sys_error _ -> ()); raise e

let upload_checked ~name f =
  match check_upload_name name with
  | Error e -> Error (Types.Upload_invalid e)
  | Ok () -> f ()

let local ~watch_dir ~poll_interval = {
  name          = "dir:" ^ watch_dir;
  workspace     = Types.default_workspace;
  poll_interval;
  on_disappear  = Mirror;
  cache_dir     = None;
  settle        = true;
  list_docs = (fun () ->
    (* readdir failing (dir missing/unmounted) raises; individual entries
       vanishing mid-listing are simply skipped. *)
    Sys.readdir watch_dir
    |> Array.to_list
    |> List.filter_map (fun f ->
         let path = Filename.concat watch_dir f in
         if f.[0] = '.' then None
         else match Unix.stat path with
           | { Unix.st_kind = Unix.S_REG; st_size; st_mtime; _ } ->
             Some { id = path; name = f; fingerprint = Printf.sprintf "%d:%.6f" st_size st_mtime }
           | _ -> None
           | exception Unix.Unix_error _ -> None));
  fetch_doc = (fun e -> e.id);
  upload = Some (fun ~name body -> upload_checked ~name (fun () ->
    let final = Filename.concat watch_dir name in
    if Sys.file_exists final then Error Types.Upload_exists
    else
      let tmp, _ = spool ~dir:watch_dir body in
      Fun.protect ~finally:(fun () -> try Sys.remove tmp with Sys_error _ -> ()) (fun () ->
        (* link(2) fails if the name was taken meanwhile: never a replace *)
        match Unix.link tmp final with
        | () -> Ok ()
        | exception Unix.Unix_error (Unix.EEXIST, _, _) -> Error Types.Upload_exists)));
}

(* S3 key -> local filename: replace '/' with '_' to avoid collisions *)
let key_to_filename key =
  String.map (fun c -> if c = '/' then '_' else c) key

let safe_etag e =
  String.map (fun c -> match c with 'a'..'z'|'A'..'Z'|'0'..'9'|'-' -> c | _ -> '_') e

(* Cache file name for an S3 object: "dir/a.pdf" + etag -> "dir_a.<etag>.pdf"
   (extension kept last), shortened if needed to leave room for ".part".
   Only the cache file is affected; the doc's name comes from the key. *)
let cache_name ~key ~etag =
  let name = key_to_filename key in
  Util.fit_file_name ~reserve:(String.length ".part") ~uniq:key
    ~stem:(Filename.remove_extension name)
    ("." ^ safe_etag etag ^ Filename.extension name)

(* S3 backend over plain HTTP — no aws CLI required.
   Credentials: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_DEFAULT_REGION.
   ~s3_url: explicit endpoint (e.g. "http://localhost:9000" for MinIO).
            When omitted, constructs the standard AWS path-style endpoint.
   The local cache is keyed by key + ETag, so an overwritten object is
   downloaded again instead of reusing the stale copy. *)
let s3 ~env ~s3_url ~bucket ~prefix ~region ~cache_dir ~poll_interval =
  let base_url = if s3_url = "" then None else Some s3_url in
  let access_key = (try Sys.getenv "AWS_ACCESS_KEY_ID"     with Not_found -> "") in
  let secret_key = (try Sys.getenv "AWS_SECRET_ACCESS_KEY" with Not_found -> "") in
  {
    name          = (if prefix = "" then "s3:" ^ bucket else Printf.sprintf "s3:%s/%s" bucket prefix);
    workspace     = Types.default_workspace;
    poll_interval;
    on_disappear  = Mirror;
    cache_dir     = Some cache_dir;
    settle        = false;   (* an object is visible only once fully uploaded *)
    list_docs = (fun () ->
      S3.list_objects ~env ~base_url ~bucket ~prefix ~region ~access_key ~secret_key
      |> List.map (fun (key, etag) ->
           { id = key; name = Filename.basename key; fingerprint = etag }));
    fetch_doc = (fun e ->
      let local_path = Filename.concat cache_dir
          (cache_name ~key:e.id ~etag:e.fingerprint) in
      if not (Sys.file_exists local_path) then
        S3.get_object ~env ~base_url ~bucket ~key:e.id ~region ~access_key ~secret_key
          ~dest_path:local_path;
      local_path);
    (* Staged in the cache dir (to sign the body with its hash), then PUT
       under the prefix.  Only PDFs: the listing shows nothing else. *)
    upload = Some (fun ~name body -> upload_checked ~name (fun () ->
      if not (Filename.check_suffix name ".pdf") then
        Error (Types.Upload_invalid "this bucket only watches .pdf files")
      else
        let key = if prefix = "" || prefix.[String.length prefix - 1] = '/'
          then prefix ^ name else prefix ^ "/" ^ name in
        let tmp, sha256 = spool ~dir:cache_dir body in
        Fun.protect ~finally:(fun () -> try Sys.remove tmp with Sys_error _ -> ()) (fun () ->
          match S3.put_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key
                  ~src:tmp ~sha256 with
          | `Created   -> Ok ()
          | `Exists    -> Error Types.Upload_exists
          | `Refused m -> Error (Types.Upload_failed ("the bucket refused it: " ^ m))
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception exn ->
            Error (Types.Upload_failed ("couldn't reach the bucket: "
                     ^ List.hd (String.split_on_char '\n' (Util.error_message exn)))))));
  }

(* --- RSS / Atom ---
   Each feed item is one entry: id = its guid (or link), name = its title,
   fingerprint = its date — an item counts as changed only when the feed says
   it was updated, not when a summary's live counters move.  Fetching writes
   the item as a local file:
   - the feed's own full text, when it carries enough of it;
   - otherwise the linked article, as text (a PDF link is saved as the PDF,
     for the usual extraction / OCR);
   - otherwise (article unreachable: 403, 404, ...) the feed's summary,
     with a note saying why, which a too-short item's failure quotes.
   Items scrolling off the feed are kept ([Keep]): nothing was deleted. *)

let feed_full_text_chars = 1500

let nonws s = String.fold_left (fun n c ->
  match c with ' ' | '\t' | '\n' | '\r' -> n | _ -> n + 1) 0 s

(* A file-name stem from a title: '/' and control characters can't be in one. *)
let slug title =
  let t = String.map (fun c -> if c = '/' || Char.code c < 32 then '_' else c) (String.trim title) in
  if t = "" || t.[0] = '.' then "item" ^ t else t

(* Write [data] to [path] via a .part file, so a half-written file never
   exists under the final name. *)
let write_atomic path data =
  let tmp = path ^ ".part" in
  Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc data);
  Sys.rename tmp path

let rss ~env ~url ~poll_interval ~cache_dir =
  let items : (string, Feed.item) Hashtbl.t = Hashtbl.create 64 in
  (* "# Title", then link, date and a note (when known), then the text *)
  let item_markdown ?(note = "") (it : Feed.item) text =
    let meta = String.concat "\n" (List.filter (( <> ) "") [it.link; it.date; note]) in
    String.concat "\n\n" (List.filter (( <> ) "") ["# " ^ it.title; meta; text]) ^ "\n" in
  (* (extension, file contents) for an item *)
  let item_file (it : Feed.item) =
    let feed_text = Html_text.of_fragment (if it.content <> "" then it.content else it.summary) in
    if nonws feed_text >= feed_full_text_chars || it.link = "" then (".md", item_markdown it feed_text)
    else
      let status, hdrs, body, _ = Http_client.fetch_url ~env it.link in
      let ctype = String.lowercase_ascii (Option.value (List.assoc_opt "content-type" hdrs) ~default:"") in
      let is_pdf = Util.contains ctype "pdf"
                   || (String.length body >= 5 && String.sub body 0 5 = "%PDF-") in
      if status = 200 && is_pdf then (".pdf", body)
      else if status = 200 then
        let page = Html_text.of_html body in
        if nonws page > nonws feed_text then (".md", item_markdown it page)
        else (".md", item_markdown it feed_text
                       ~note:"(The linked page has no more text than the feed.)")
      else (".md", item_markdown it feed_text
                     ~note:(Printf.sprintf "(The linked article couldn't be read: HTTP %d.)" status))
  in
  {
    name          = "rss:" ^ url;
    workspace     = Types.default_workspace;
    poll_interval;
    on_disappear  = Keep;
    cache_dir     = Some cache_dir;
    settle        = false;
    list_docs = (fun () ->
      let status, _, body, _ = Http_client.fetch_url ~env url
          ~headers:["Accept", "application/rss+xml, application/atom+xml, application/xml;q=0.9, */*;q=0.8"] in
      if status <> 200 then failwith (Printf.sprintf "feed returned HTTP %d" status);
      Feed.parse body |> List.map (fun (it : Feed.item) ->
        Hashtbl.replace items it.id it;
        { id = it.id; name = it.title; fingerprint = it.date }));
    fetch_doc = (fun e ->
      match Hashtbl.find_opt items e.id with
      | None -> failwith "item is no longer in the feed"
      | Some it ->
        let tag = String.sub (Digest.to_hex (Digest.string (e.id ^ "\n" ^ e.fingerprint))) 0 10 in
        let existing ext = Filename.concat cache_dir
            (Util.fit_file_name ~reserve:(String.length ".part") ~uniq:e.id
               ~stem:(slug it.title) ("." ^ tag ^ ext)) in
        match List.find_opt Sys.file_exists [existing ".md"; existing ".pdf"] with
        | Some path -> path
        | None ->
          let ext, data = item_file it in
          let path = existing ext in
          write_atomic path data;
          path);
    upload = None;   (* a feed's items come from the feed *)
  }

(* --- Specs and the registry of source kinds ---
   A source is configured as "<kind>:<target>", e.g.
     dir:/srv/papers
     s3://bucket/prefix?endpoint=https://...&region=auto&interval=120
   Each kind parses its own target, so a kind whose target is a URL (rss)
   can keep the URL's own query.  Adding a kind = one entry in [kinds]. *)

type kind = {
  scheme : string;
  usage  : string;
  make   : env:Eio_unix.Stdenv.base -> data_dir:string -> string -> (t, string) result;
}

(* "target?k=v&k2=v2" -> target, [k, v; ...] (values taken literally). *)
let split_params rest =
  match String.index_opt rest '?' with
  | None -> Ok (rest, [])
  | Some i ->
    let target = String.sub rest 0 i in
    let q = String.sub rest (i + 1) (String.length rest - i - 1) in
    let rec go acc = function
      | [] -> Ok (target, List.rev acc)
      | "" :: tl -> go acc tl
      | kv :: tl ->
        match String.index_opt kv '=' with
        | Some j when j > 0 ->
          go ((String.sub kv 0 j, String.sub kv (j + 1) (String.length kv - j - 1)) :: acc) tl
        | _ -> Error (Printf.sprintf "bad parameter %S (expected key=value)" kv)
    in
    go [] (String.split_on_char '&' q)

let ( let* ) = Result.bind

(* Reject parameters the kind doesn't know: a typo must not be ignored. *)
let check_params ~allowed params =
  match List.find_opt (fun (k, _) -> not (List.mem k allowed)) params with
  | Some (k, _) -> Error (Printf.sprintf "unknown parameter %S (known: %s)" k (String.concat ", " allowed))
  | None -> Ok ()

let interval_param params ~default =
  match List.assoc_opt "interval" params with
  | None -> Ok default
  | Some v ->
    match float_of_string_opt v with
    | Some f when f >= 1.0 -> Ok f
    | _ -> Error (Printf.sprintf "interval must be a number of seconds >= 1, got %S" v)

let dir_kind = {
  scheme = "dir";
  usage  = "dir:PATH[?interval=SECONDS]   (default interval 5)";
  make   = (fun ~env:_ ~data_dir:_ rest ->
    let* path, params = split_params rest in
    let* () = check_params ~allowed:["interval"] params in
    let* poll_interval = interval_param params ~default:5.0 in
    (* "papers/" and "papers" are the same source: the name must not differ *)
    let rec strip p = if String.length p > 1 && p.[String.length p - 1] = '/'
      then strip (String.sub p 0 (String.length p - 1)) else p in
    let path = strip path in
    if path = "" then Error "missing directory path"
    else begin
      Util.mkdir_p path;
      Ok (local ~watch_dir:path ~poll_interval)
    end);
}

let s3_kind = {
  scheme = "s3";
  usage  = "s3://BUCKET[/PREFIX][?endpoint=URL&region=REGION&interval=SECONDS]   \
            (default interval 60; credentials from AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY)";
  make   = (fun ~env ~data_dir rest ->
    let* target, params = split_params rest in
    let* () = check_params ~allowed:["endpoint"; "region"; "interval"] params in
    let* poll_interval = interval_param params ~default:60.0 in
    if not (String.starts_with ~prefix:"//" target) then Error "expected s3://BUCKET[/PREFIX]"
    else
      let path = String.sub target 2 (String.length target - 2) in
      let bucket, prefix = match String.index_opt path '/' with
        | Some i -> String.sub path 0 i, String.sub path (i + 1) (String.length path - i - 1)
        | None   -> path, "" in
      if bucket = "" then Error "missing bucket"
      else
        let env_or k d = match Sys.getenv_opt k with Some v when v <> "" -> v | _ -> d in
        let s3_url = Option.value (List.assoc_opt "endpoint" params)
                       ~default:(env_or "AWS_ENDPOINT_URL" "") in
        let region = Option.value (List.assoc_opt "region" params)
                       ~default:(env_or "AWS_DEFAULT_REGION" "us-east-1") in
        (* one cache dir per source, so equal keys in two buckets never collide *)
        let cache_dir = Filename.concat (Filename.concat data_dir "s3")
            (String.sub Digestif.SHA256.(to_hex (digest_string (bucket ^ "/" ^ prefix ^ "@" ^ s3_url))) 0 16) in
        Util.mkdir_p cache_dir;
        Ok (s3 ~env ~s3_url ~bucket ~prefix ~region ~cache_dir ~poll_interval));
}

(* "URL#k=v&k2=v2": dwitter's parameters go after '#' (never sent to the
   server), so the feed URL keeps its own query string. *)
let rss_kind = {
  scheme = "rss";
  usage  = "rss:URL[#interval=SECONDS]   (RSS or Atom over http(s); default interval 900)";
  make   = (fun ~env ~data_dir rest ->
    let url, frag = match String.index_opt rest '#' with
      | Some i -> String.sub rest 0 i, "?" ^ String.sub rest (i + 1) (String.length rest - i - 1)
      | None   -> rest, "" in
    let* _, params = split_params frag in
    let* () = check_params ~allowed:["interval"] params in
    let* poll_interval = interval_param params ~default:900.0 in
    if not (String.starts_with ~prefix:"http://" url || String.starts_with ~prefix:"https://" url)
    then Error "expected rss:http(s)://..."
    else
      let cache_dir = Filename.concat (Filename.concat data_dir "rss")
          (String.sub Digestif.SHA256.(to_hex (digest_string url)) 0 16) in
      Util.mkdir_p cache_dir;
      Ok (rss ~env ~url ~poll_interval ~cache_dir));
}

let kinds = [dir_kind; s3_kind; rss_kind]

(* Parents of the per-source cache dirs: a dir under them that no configured
   source uses belongs to a source that was removed. *)
let cache_roots ~data_dir = List.map (Filename.concat data_dir) ["s3"; "rss"]

let usage () = String.concat "\n" (List.map (fun k -> "  " ^ k.usage) kinds)

(* How a source is shown to readers of the public feed: its kind, then a
   folder by its last path segment (never the server's paths), a bucket as
   bucket/prefix, a feed by its URL without the scheme.  The kind comes
   first so searching for it ("rss") finds every source of that kind.  Two
   sources may share a label. *)
let label name =
  match String.index_opt name ':' with
  | None -> name
  | Some i ->
    let kind = String.sub name 0 i and target = String.sub name (i + 1) (String.length name - i - 1) in
    let drop_prefix p s = if String.starts_with ~prefix:p s
      then String.sub s (String.length p) (String.length s - String.length p) else s in
    kind ^ " " ^ match kind with
    | "dir" -> Filename.basename target
    | "rss" -> drop_prefix "//" (drop_prefix "https:" (drop_prefix "http:" target))
    | _     -> target

(* A workspace's inbox: a folder dwitter owns and always watches, where
   uploads can go and that goes with the workspace.  Default's is
   DATA_DIR/docs, the folder dwitter has always watched by default. *)
(* Where a workspace other than Default keeps its files: they go with it. *)
let workspace_dir ~data_dir (Types.WorkspaceId w) =
  Filename.concat data_dir (Printf.sprintf "workspaces/%d" w)

let inbox_dir ~data_dir workspace =
  if workspace = Types.default_workspace then Filename.concat data_dir "docs"
  else Filename.concat (workspace_dir ~data_dir workspace) "inbox"

let inbox ~data_dir workspace =
  let watch_dir = inbox_dir ~data_dir workspace in
  Util.mkdir_p watch_dir;
  { (local ~watch_dir ~poll_interval:5.0) with workspace }

(* Parse "<kind>:<target>" with the matching kind. *)
let of_spec ~env ~data_dir spec =
  let spec = String.trim spec in
  match String.index_opt spec ':' with
  | None -> Error "expected KIND:TARGET"
  | Some i ->
    let scheme = String.lowercase_ascii (String.sub spec 0 i) in
    let rest = String.sub spec (i + 1) (String.length spec - i - 1) in
    match List.find_opt (fun k -> k.scheme = scheme) kinds with
    | None -> Error (Printf.sprintf "unknown source kind %S (known: %s)" scheme
                       (String.concat ", " (List.map (fun k -> k.scheme) kinds)))
    | Some k -> k.make ~env ~data_dir rest
