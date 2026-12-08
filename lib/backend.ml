(* A document source.  [fingerprint] changes whenever the object may have
   changed (local: size + mtime; S3: ETag); the watcher only re-hashes on a
   fingerprint change.  [list_docs] raises if the listing can't be produced —
   an empty list always means "no documents". *)
type entry = {
  id          : string;
  fingerprint : string;
}

type t = {
  list_docs : unit -> entry list;
  fetch_doc : entry -> string;   (* -> local path; raises on failure *)
}

let local ~watch_dir = {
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
             Some { id = path; fingerprint = Printf.sprintf "%d:%.6f" st_size st_mtime }
           | _ -> None
           | exception Unix.Unix_error _ -> None));
  fetch_doc = (fun e -> e.id);
}

(* S3 key -> local filename: replace '/' with '_' to avoid collisions *)
let key_to_filename key =
  String.map (fun c -> if c = '/' then '_' else c) key

let safe_etag e =
  String.map (fun c -> match c with 'a'..'z'|'A'..'Z'|'0'..'9'|'-' -> c | _ -> '_') e

(* Filesystems cap one file name at 255 bytes (NAME_MAX); keep room for the
   ".part" suffix used while downloading. *)
let max_name_bytes = 255 - String.length ".part"

(* [s] cut to at most [n] bytes, never inside a UTF-8 sequence. *)
let utf8_prefix s n =
  if String.length s <= n then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back n)

(* Cache file name for an S3 object: "dir/a.pdf" + etag -> "dir_a.<etag>.pdf"
   (extension kept last).  Too-long names get their stem shortened plus a
   hash of the full key, so two long keys with a common prefix stay apart.
   Only the cache file is renamed; the doc's name comes from the key. *)
let cache_name ~key ~etag =
  let name = key_to_filename key in
  let stem = Filename.remove_extension name and ext = Filename.extension name in
  let tail = "." ^ safe_etag etag ^ ext in
  if String.length stem + String.length tail <= max_name_bytes then stem ^ tail
  else
    let tag = "~" ^ String.sub Digestif.SHA256.(to_hex (digest_string key)) 0 12 in
    utf8_prefix stem (max_name_bytes - String.length tail - String.length tag) ^ tag ^ tail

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
    list_docs = (fun () ->
      S3.list_objects ~env ~base_url ~bucket ~prefix ~region ~access_key ~secret_key
      |> List.map (fun (key, etag) -> { id = key; fingerprint = etag }));
    fetch_doc = (fun e ->
      let local_path = Filename.concat cache_dir
          (cache_name ~key:e.id ~etag:e.fingerprint) in
      if not (Sys.file_exists local_path) then
        S3.get_object ~env ~base_url ~bucket ~key:e.id ~region ~access_key ~secret_key
          ~dest_path:local_path;
      local_path);
  }
