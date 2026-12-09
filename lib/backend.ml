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
  name          : string;          (* unique among the configured sources *)
  poll_interval : float;           (* seconds between listings *)
  on_disappear  : on_disappear;
  list_docs     : unit -> entry list;
  fetch_doc     : entry -> string; (* -> local path; raises on failure *)
}

let local ~watch_dir = {
  name          = "dir:" ^ watch_dir;
  poll_interval = 5.0;
  on_disappear  = Mirror;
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
let s3 ~env ~s3_url ~bucket ~prefix ~region ~cache_dir =
  let base_url = if s3_url = "" then None else Some s3_url in
  let access_key = (try Sys.getenv "AWS_ACCESS_KEY_ID"     with Not_found -> "") in
  let secret_key = (try Sys.getenv "AWS_SECRET_ACCESS_KEY" with Not_found -> "") in
  {
    name          = Printf.sprintf "s3:%s/%s" bucket prefix;
    poll_interval = 60.0;   (* LIST requests are billed *)
    on_disappear  = Mirror;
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
  }
