type t = {
  list_docs : unit -> string list;
  fetch_doc : string -> string;   (* id -> local path *)
}

let local ~watch_dir = {
  list_docs = (fun () ->
    (* Every filesystem call can race with the user deleting files. *)
    match Sys.readdir watch_dir with
    | exception Sys_error _ -> []
    | entries ->
      entries
      |> Array.to_list
      |> List.filter (fun f ->
           f.[0] <> '.' &&
           (try not (Sys.is_directory (Filename.concat watch_dir f))
            with Sys_error _ -> false))
      |> List.map (Filename.concat watch_dir));
  fetch_doc = (fun path -> path);
}

(* S3 key -> local filename: replace '/' with '_' to avoid collisions *)
let key_to_filename key =
  String.map (fun c -> if c = '/' then '_' else c) key

(* S3 backend over plain HTTP — no aws CLI required.
   Credentials: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_DEFAULT_REGION.
   ~s3_url: explicit endpoint (e.g. "http://localhost:9000" for MinIO).
            When omitted, constructs the standard AWS path-style endpoint. *)
let s3 ~env ~s3_url ~bucket ~prefix ~region ~cache_dir =
  let base_url = if s3_url = "" then None else Some s3_url in
  let access_key = (try Sys.getenv "AWS_ACCESS_KEY_ID"     with Not_found -> "") in
  let secret_key = (try Sys.getenv "AWS_SECRET_ACCESS_KEY" with Not_found -> "") in
  {
    list_docs = (fun () ->
      S3.list_objects ~env ~base_url ~bucket ~prefix ~region ~access_key ~secret_key);
    fetch_doc = (fun key ->
      let local_path = Filename.concat cache_dir (key_to_filename key) in
      if Sys.file_exists local_path then local_path
      else begin
        S3.get_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key
          ~dest_path:local_path;
        local_path
      end);
  }
