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
  name          : string;                (* unique among its workspace's sources *)
  spec          : string;                (* what it was made from, options and all *)
  workspace     : Types.workspace_id;    (* the workspace its documents belong to *)
  poll_interval : float;                 (* seconds between listings *)
  on_disappear  : on_disappear;
  cache_dir     : string option;         (* where it keeps local copies it fetched: files
                                            there are dwitter's to delete once no doc
                                            needs them (None: the files are the user's) *)
  settle        : bool;                  (* wait until an entry is unchanged across two
                                            listings before fetching it: for files that
                                            may still be being written (a folder).  S3
                                            objects and feed items appear complete. *)
  list_docs     : unit -> entry list;
  fetch_doc     : entry -> string;       (* -> local path; raises on failure *)
  upload        : Types.upload option;   (* None: it takes no uploads (a feed) *)
}

(* [s] from just past index [i] to its end. *)
let after s i = String.sub s (i + 1) (String.length s - i - 1)

let short_hash s = String.sub Digestif.SHA256.(to_hex (digest_string s)) 0 16

let remove_quietly path = try Sys.remove path with Sys_error _ -> ()

(* --- Uploads --- *)

(* A file name an upload may use: one path segment, no hidden file, nothing
   a shell or a file system would trip on. *)
let check_upload_name name =
  let bad_char c = c = '/' || c = '\\' || Char.code c < 32 || c = '\127' in
  if name = "" then Error "empty file name"
  else if String.length name > 200 then Error "file name too long (200 bytes at most)"
  else if name.[0] = '.' then Error "file name can't start with '.'"
  else if String.exists bad_char name then Error "file name can't contain '/', '\\' or control characters"
  else Ok ()

(* Write an upload's [body] to a hidden temp file in [dir] (listings skip
   dotfiles), so it is never seen half-written.  -> (temp file, its SHA-256
   hex).  The caller gives it its name, and removes it. *)
let spool ~dir body =
  let tmp = Filename.concat dir (".upload-" ^ Util.random_hex 6 ^ ".part") in
  let write oc =
    let digest = ref Digestif.SHA256.empty in
    body (fun chunk ->
      Out_channel.output_string oc chunk;
      digest := Digestif.SHA256.feed_string !digest chunk);
    Digestif.SHA256.(to_hex (get !digest))
  in
  match Out_channel.with_open_bin tmp write with
  | sha -> (tmp, sha)
  | exception e ->
      remove_quietly tmp;
      raise e

let upload_checked ~name f =
  match check_upload_name name with
  | Error e -> Error (Types.Upload_invalid e)
  | Ok () -> f ()

(* [use tmp] on the spooled body, the temp file removed after. *)
let with_spooled ~dir body use =
  let tmp, sha = spool ~dir body in
  Fun.protect ~finally:(fun () -> remove_quietly tmp) (fun () -> use tmp sha)

(* --- Folders --- *)

(* readdir failing (dir missing/unmounted) raises; individual entries
   vanishing mid-listing are simply skipped. *)
let local_listing watch_dir () =
  let entry name =
    let path = Filename.concat watch_dir name in
    match Unix.stat path with
    | { Unix.st_kind = Unix.S_REG; st_size; st_mtime; _ } ->
        Some { id = path; name; fingerprint = Printf.sprintf "%d:%.6f" st_size st_mtime }
    | _ -> None
    | exception Unix.Unix_error _ -> None
  in
  Sys.readdir watch_dir
  |> Array.to_list
  |> List.filter (fun name -> name.[0] <> '.')
  |> List.filter_map entry

let local_upload watch_dir ~name body =
  let final = Filename.concat watch_dir name in
  (* link(2) fails if the name was taken meanwhile: never a replace *)
  let link tmp _sha =
    match Unix.link tmp final with
    | () -> Ok ()
    | exception Unix.Unix_error (Unix.EEXIST, _, _) -> Error Types.Upload_exists
  in
  upload_checked ~name (fun () ->
    if Sys.file_exists final then Error Types.Upload_exists
    else with_spooled ~dir:watch_dir body link)

let local ~watch_dir ~poll_interval =
  { name          = "dir:" ^ watch_dir
  ; spec          = "dir:" ^ watch_dir
  ; workspace     = Types.default_workspace
  ; poll_interval
  ; on_disappear  = Mirror
  ; cache_dir     = None
  ; settle        = true
  ; list_docs     = local_listing watch_dir
  ; fetch_doc     = (fun e -> e.id)
  ; upload        = Some (local_upload watch_dir)
  }

(* --- S3 buckets --- *)

(* S3 key -> local filename: replace '/' with '_' to avoid collisions *)
let key_to_filename key = String.map (fun c -> if c = '/' then '_' else c) key

let safe_etag etag =
  let safe = function
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-') as c -> c
    | _ -> '_'
  in
  String.map safe etag

(* Cache file name for an S3 object: "dir/a.pdf" + etag -> "dir_a.<etag>.pdf"
   (extension kept last), shortened if needed to leave room for ".part".
   Only the cache file is affected; the doc's name comes from the key. *)
let cache_name ~key ~etag =
  let name = key_to_filename key in
  let suffix = "." ^ safe_etag etag ^ Filename.extension name in
  Util.fit_file_name ~reserve:(String.length ".part") ~uniq:key ~stem:(Filename.remove_extension name) suffix

(* S3 backend over plain HTTP — no aws CLI required.
   Credentials: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_DEFAULT_REGION.
   ~s3_url: explicit endpoint (e.g. "http://localhost:9000" for MinIO).
            When omitted, constructs the standard AWS path-style endpoint.
   The local cache is keyed by key + ETag, so an overwritten object is
   downloaded again instead of reusing the stale copy. *)
let s3 ~env ~s3_url ~bucket ~prefix ~region ~cache_dir ~poll_interval =
  let base_url = if s3_url = "" then None else Some s3_url in
  let credential name = Option.value ~default:"" (Sys.getenv_opt name) in
  let access_key = credential "AWS_ACCESS_KEY_ID" in
  let secret_key = credential "AWS_SECRET_ACCESS_KEY" in
  let list_docs () =
    S3.list_objects ~env ~base_url ~bucket ~prefix ~region ~access_key ~secret_key
    |> List.map (fun (key, etag) -> { id = key; name = Filename.basename key; fingerprint = etag })
  in
  let fetch_doc e =
    let local_path = Filename.concat cache_dir (cache_name ~key:e.id ~etag:e.fingerprint) in
    if not (Sys.file_exists local_path) then
      S3.get_object ~env ~base_url ~bucket ~key:e.id ~region ~access_key ~secret_key ~dest_path:local_path;
    local_path
  in
  let key_of name =
    if prefix = "" || prefix.[String.length prefix - 1] = '/' then prefix ^ name else prefix ^ "/" ^ name
  in
  let first_line message = List.hd (String.split_on_char '\n' message) in
  let put key tmp sha256 =
    match S3.put_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key ~src:tmp ~sha256 with
    | `Created -> Ok ()
    | `Exists -> Error Types.Upload_exists
    | `Refused m -> Error (Types.Upload_failed ("the bucket refused it: " ^ m))
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn ->
        Error (Types.Upload_failed ("couldn't reach the bucket: " ^ first_line (Util.error_message exn)))
  in
  (* Staged in the cache dir (to sign the body with its hash), then PUT
     under the prefix.  Only PDFs: the listing shows nothing else. *)
  let upload ~name body =
    upload_checked ~name (fun () ->
      if not (Filename.check_suffix name ".pdf") then
        Error (Types.Upload_invalid "this bucket only watches .pdf files")
      else with_spooled ~dir:cache_dir body (put (key_of name)))
  in
  { name          = (if prefix = "" then "s3:" ^ bucket else Printf.sprintf "s3:%s/%s" bucket prefix)
  ; spec          = (if prefix = "" then "s3:" ^ bucket else Printf.sprintf "s3:%s/%s" bucket prefix)
  ; workspace     = Types.default_workspace
  ; poll_interval
  ; on_disappear  = Mirror
  ; cache_dir     = Some cache_dir
  ; settle        = false   (* an object is visible only once fully uploaded *)
  ; list_docs
  ; fetch_doc
  ; upload        = Some upload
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

(* A file-name stem from a title: '/' and control characters can't be in one. *)
let slug title =
  let safe c = if c = '/' || Char.code c < 32 then '_' else c in
  let t = String.map safe (String.trim title) in
  if t = "" || t.[0] = '.' then "item" ^ t else t

(* Write [data] to [path] via a .part file, so a half-written file never
   exists under the final name. *)
let write_atomic path data =
  let tmp = path ^ ".part" in
  Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc data);
  Sys.rename tmp path

let non_empty parts = List.filter (( <> ) "") parts

(* "# Title", then link, date and a note (when known), then the text *)
let item_markdown ?(note = "") (item : Feed.item) text =
  let meta = String.concat "\n" (non_empty [ item.link; item.date; note ]) in
  String.concat "\n\n" (non_empty [ "# " ^ item.title; meta; text ]) ^ "\n"

(* (extension, file contents) for an item *)
let item_file ~env (item : Feed.item) =
  let feed_html = if item.content <> "" then item.content else item.summary in
  let feed_text = Html_text.of_fragment feed_html in
  let as_markdown ?note text = (".md", item_markdown ?note item text) in
  let from_article () =
    let status, headers, body, _ = Http_client.fetch_url ~env item.link in
    let content_type =
      List.assoc_opt "content-type" headers
      |> Option.value ~default:""
      |> String.lowercase_ascii
    in
    let is_pdf = Util.contains content_type "pdf" || String.starts_with ~prefix:"%PDF-" body in
    if status = 200 && is_pdf then (".pdf", body)
    else if status = 200 then
      let page = Html_text.of_html body in
      if Ocr.nonws page > Ocr.nonws feed_text then as_markdown page
      else as_markdown feed_text ~note:"(The linked page has no more text than the feed.)"
    else as_markdown feed_text ~note:(Printf.sprintf "(The linked article couldn't be read: HTTP %d.)" status)
  in
  if Ocr.nonws feed_text >= feed_full_text_chars || item.link = "" then as_markdown feed_text
  else from_article ()

let feed_accept = "application/rss+xml, application/atom+xml, application/xml;q=0.9, */*;q=0.8"

let rss ~env ~url ~poll_interval ~cache_dir =
  let items : (string, Feed.item) Hashtbl.t = Hashtbl.create 64 in
  let list_docs () =
    let status, _, body, _ = Http_client.fetch_url ~env url ~headers:[ ("Accept", feed_accept) ] in
    if status <> 200 then failwith (Printf.sprintf "feed returned HTTP %d" status);
    let entry (item : Feed.item) =
      Hashtbl.replace items item.id item;
      { id = item.id; name = item.title; fingerprint = item.date }
    in
    List.map entry (Feed.parse body)
  in
  let fetch_doc e =
    let item =
      match Hashtbl.find_opt items e.id with
      | Some item -> item
      | None -> failwith "item is no longer in the feed"
    in
    let tag = String.sub (Digest.to_hex (Digest.string (e.id ^ "\n" ^ e.fingerprint))) 0 10 in
    let path_for extension =
      let file = Util.fit_file_name ~reserve:(String.length ".part") ~uniq:e.id ~stem:(slug item.title) ("." ^ tag ^ extension) in
      Filename.concat cache_dir file
    in
    match List.find_opt Sys.file_exists [ path_for ".md"; path_for ".pdf" ] with
    | Some path -> path
    | None ->
        let extension, data = item_file ~env item in
        let path = path_for extension in
        write_atomic path data;
        path
  in
  { name          = "rss:" ^ url
  ; spec          = "rss:" ^ url
  ; workspace     = Types.default_workspace
  ; poll_interval
  ; on_disappear  = Keep
  ; cache_dir     = Some cache_dir
  ; settle        = false
  ; list_docs
  ; fetch_doc
  ; upload        = None   (* a feed's items come from the feed *)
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

let ( let* ) = Result.bind

(* "target?k=v&k2=v2" -> target, [k, v; ...] (values taken literally). *)
let split_params rest =
  let param kv =
    match String.index_opt kv '=' with
    | Some j when j > 0 -> Ok (String.sub kv 0 j, after kv j)
    | _ -> Error (Printf.sprintf "bad parameter %S (expected key=value)" kv)
  in
  let rec all parsed = function
    | [] -> Ok (List.rev parsed)
    | "" :: rest -> all parsed rest
    | kv :: rest ->
        let* p = param kv in
        all (p :: parsed) rest
  in
  match String.index_opt rest '?' with
  | None -> Ok (rest, [])
  | Some i ->
      let* params = all [] (String.split_on_char '&' (after rest i)) in
      Ok (String.sub rest 0 i, params)

(* Reject parameters the kind doesn't know: a typo must not be ignored. *)
let check_params ~allowed params =
  match List.find_opt (fun (k, _) -> not (List.mem k allowed)) params with
  | Some (k, _) -> Error (Printf.sprintf "unknown parameter %S (known: %s)" k (String.concat ", " allowed))
  | None -> Ok ()

let interval_param params ~default =
  match List.assoc_opt "interval" params with
  | None -> Ok default
  | Some v ->
      (match float_of_string_opt v with
       | Some f when f >= 1.0 -> Ok f
       | _ -> Error (Printf.sprintf "interval must be a number of seconds >= 1, got %S" v))

(* A source's own cache dir under DATA_DIR/<kind>, named by what it reads,
   so equal names in two sources never collide. *)
let cache_dir_for ~data_dir kind what =
  let dir = Filename.concat (Filename.concat data_dir kind) (short_hash what) in
  Util.mkdir_p dir;
  dir

let make_dir ~env:_ ~data_dir:_ rest =
  (* "papers/" and "papers" are the same source: the name must not differ *)
  let rec strip p =
    if String.length p > 1 && p.[String.length p - 1] = '/' then strip (String.sub p 0 (String.length p - 1))
    else p
  in
  let* path, params = split_params rest in
  let* () = check_params ~allowed:[ "interval" ] params in
  let* poll_interval = interval_param params ~default:5.0 in
  let path = strip path in
  if path = "" then Error "missing directory path"
  else begin
    Util.mkdir_p path;
    Ok (local ~watch_dir:path ~poll_interval)
  end

let make_s3 ~env ~data_dir rest =
  let env_or name default =
    match Sys.getenv_opt name with
    | Some v when v <> "" -> v
    | _ -> default
  in
  let* target, params = split_params rest in
  let* () = check_params ~allowed:[ "endpoint"; "region"; "interval" ] params in
  let* poll_interval = interval_param params ~default:60.0 in
  let param name default = Option.value (List.assoc_opt name params) ~default in
  let bucket_and_prefix path =
    match String.index_opt path '/' with
    | Some i -> (String.sub path 0 i, after path i)
    | None -> (path, "")
  in
  if not (String.starts_with ~prefix:"//" target) then Error "expected s3://BUCKET[/PREFIX]"
  else
    let bucket, prefix = bucket_and_prefix (String.sub target 2 (String.length target - 2)) in
    let s3_url = param "endpoint" (env_or "AWS_ENDPOINT_URL" "") in
    let region = param "region" (env_or "AWS_DEFAULT_REGION" "us-east-1") in
    if bucket = "" then Error "missing bucket"
    else
      let cache_dir = cache_dir_for ~data_dir "s3" (bucket ^ "/" ^ prefix ^ "@" ^ s3_url) in
      Ok (s3 ~env ~s3_url ~bucket ~prefix ~region ~cache_dir ~poll_interval)

(* "URL#k=v&k2=v2": dwitter's parameters go after '#' (never sent to the
   server), so the feed URL keeps its own query string. *)
let make_rss ~env ~data_dir rest =
  let url, fragment =
    match String.index_opt rest '#' with
    | Some i -> (String.sub rest 0 i, "?" ^ after rest i)
    | None -> (rest, "")
  in
  let is_http = String.starts_with ~prefix:"http://" url || String.starts_with ~prefix:"https://" url in
  let* _, params = split_params fragment in
  let* () = check_params ~allowed:[ "interval" ] params in
  let* poll_interval = interval_param params ~default:900.0 in
  if not is_http then Error "expected rss:http(s)://..."
  else Ok (rss ~env ~url ~poll_interval ~cache_dir:(cache_dir_for ~data_dir "rss" url))

let kinds =
  [ { scheme = "dir"
    ; usage = "dir:PATH[?interval=SECONDS]   (default interval 5)"
    ; make = make_dir
    }
  ; { scheme = "s3"
    ; usage =
        "s3://BUCKET[/PREFIX][?endpoint=URL&region=REGION&interval=SECONDS]   \
         (default interval 60; credentials from AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY)"
    ; make = make_s3
    }
  ; { scheme = "rss"
    ; usage = "rss:URL[#interval=SECONDS]   (RSS or Atom over http(s); default interval 900)"
    ; make = make_rss
    }
  ]

(* Parents of the per-source cache dirs: a dir under them that no configured
   source uses belongs to a source that was removed. *)
let cache_roots ~data_dir = List.map (Filename.concat data_dir) [ "s3"; "rss" ]

let usage () =
  kinds
  |> List.map (fun k -> "  " ^ k.usage)
  |> String.concat "\n"

(* How a source is shown to readers of the public feed: its kind, then a
   folder by its last path segment (never the server's paths), a bucket as
   bucket/prefix, a feed by its URL without the scheme.  The kind comes
   first so searching for it ("rss") finds every source of that kind.  Two
   sources may share a label. *)
let label name =
  let drop_prefix prefix s =
    if String.starts_with ~prefix s then String.sub s (String.length prefix) (String.length s - String.length prefix)
    else s
  in
  let shown kind target =
    match kind with
    | "dir" -> Filename.basename target
    | "rss" -> target |> drop_prefix "http:" |> drop_prefix "https:" |> drop_prefix "//"
    | _ -> target
  in
  match String.index_opt name ':' with
  | None -> name
  | Some i ->
      let kind = String.sub name 0 i in
      kind ^ " " ^ shown kind (after name i)

(* --- Workspaces' own folders --- *)

(* Where a workspace other than Default keeps its files: they go with it. *)
let workspace_dir ~data_dir (Types.WorkspaceId w) =
  Filename.concat data_dir (Printf.sprintf "workspaces/%d" w)

(* A workspace's inbox: a folder dwitter owns and always watches, where
   uploads can go and that goes with the workspace.  Default's is
   DATA_DIR/docs, the folder dwitter has always watched by default. *)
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
  let known () = String.concat ", " (List.map (fun k -> k.scheme) kinds) in
  match String.index_opt spec ':' with
  | None -> Error "expected KIND:TARGET"
  | Some i ->
      let scheme = String.lowercase_ascii (String.sub spec 0 i) in
      (match List.find_opt (fun k -> k.scheme = scheme) kinds with
       | None -> Error (Printf.sprintf "unknown source kind %S (known: %s)" scheme (known ()))
       | Some kind -> kind.make ~env ~data_dir (after spec i) |> Result.map (fun (src : t) -> { src with spec }))
