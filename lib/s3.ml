(* S3 HTTP client — AWS Signature Version 4, path-style, plain HTTP.
   Credentials: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY.
   Works with AWS S3 and any S3-compatible service. *)

(* --- Crypto helpers (digestif) --- *)

let sha256_hex s = Digestif.SHA256.(to_hex (digest_string s))

let hmac_sha256_raw ~key data = Digestif.SHA256.(to_raw_string (hmac_string ~key data))

let url_encode = Util.url_encode

(* --- UTC datetime --- *)

let utc_datetime () =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d%02d%02dT%02d%02d%02dZ"
    (1900 + t.tm_year) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec

(* --- AWS Signature V4 --- *)

let by_name (a, _) (b, _) = compare a b

let query_string params =
  params
  |> List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v)
  |> String.concat "&"

(* The Authorization header value for a request, and the headers it signs. *)
let sign_v4 ?(payload_hash = sha256_hex "") ~access_key ~secret_key ~region ~service
    ~datetime ~method_ ~path ~query_params ~req_headers () =
  let date = String.sub datetime 0 8 in
  (* canonical headers: sorted, lowercase name, trimmed value *)
  let all_headers =
    req_headers @ [ ("x-amz-content-sha256", payload_hash); ("x-amz-date", datetime) ]
    |> List.map (fun (k, v) -> (String.lowercase_ascii k, String.trim v))
    |> List.sort by_name
  in
  let canonical_headers =
    all_headers
    |> List.map (fun (k, v) -> k ^ ":" ^ v ^ "\n")
    |> String.concat ""
  in
  let signed_headers = all_headers |> List.map fst |> String.concat ";" in
  (* canonical query string: sorted, URL-encoded *)
  let canonical_query = query_string (List.sort by_name query_params) in
  let canonical_request =
    String.concat "\n"
      [ method_; path; canonical_query; canonical_headers; signed_headers; payload_hash ]
  in
  let credential_scope = String.concat "/" [ date; region; service; "aws4_request" ] in
  let string_to_sign =
    String.concat "\n" [ "AWS4-HMAC-SHA256"; datetime; credential_scope; sha256_hex canonical_request ]
  in
  let signing_key =
    [ date; region; service; "aws4_request" ]
    |> List.fold_left (fun key data -> hmac_sha256_raw ~key data) ("AWS4" ^ secret_key)
  in
  let signature = Util.to_hex (hmac_sha256_raw ~key:signing_key string_to_sign) in
  let authorization =
    Printf.sprintf "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
      access_key credential_scope signed_headers signature
  in
  (authorization, all_headers)

(* The full header list for an authenticated request (GET unless [method_]
   says otherwise; [payload_hash]: SHA-256 hex of the body). *)
let auth_headers ?(method_ = "GET") ?payload_hash ?(extra = [])
    ~access_key ~secret_key ~region ~host ~datetime ~path ~query_params () =
  let authorization, signed =
    sign_v4 ?payload_hash ~access_key ~secret_key ~region ~service:"s3"
      ~datetime ~method_ ~path ~query_params ~req_headers:(("host", host) :: extra) ()
  in
  ("authorization", authorization) :: signed

(* --- XML helpers --- *)

(* [s] with every [target] replaced by [by]. *)
let replace_all ~target ~by s =
  let n = String.length s in
  let m = String.length target in
  let out = Buffer.create n in
  let rec go i =
    if i < n then
      if i + m <= n && String.sub s i m = target then begin
        Buffer.add_string out by;
        go (i + m)
      end
      else begin
        Buffer.add_char out s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents out

(* Decode the five predefined XML entities. *)
let xml_decode s =
  [ ("&amp;", "&"); ("&lt;", "<"); ("&gt;", ">"); ("&quot;", "\""); ("&apos;", "'") ]
  |> List.fold_left (fun text (target, by) -> replace_all ~target ~by text) s

(* The text of every <tag>...</tag> in [xml], decoded, in order. *)
let extract_xml_all tag xml =
  let opening = "<" ^ tag ^ ">" in
  let closing = "</" ^ tag ^ ">" in
  let n = String.length xml in
  let at i token = i + String.length token <= n && String.sub xml i (String.length token) = token in
  let rec close_from j = if j + String.length closing > n || at j closing then j else close_from (j + 1) in
  let rec go i found =
    if i + String.length opening > n then List.rev found
    else if not (at i opening) then go (i + 1) found
    else begin
      let start = i + String.length opening in
      let stop = close_from start in
      let found =
        if stop + String.length closing <= n then xml_decode (String.sub xml start (stop - start)) :: found
        else found
      in
      go (stop + String.length closing) found
    end
  in
  go 0 []

let first_xml tag xml =
  match extract_xml_all tag xml with
  | x :: _ -> x
  | [] -> ""

(* URL-encode an S3 key: encode each path segment but preserve '/' separators. *)
let encode_key key =
  String.split_on_char '/' key
  |> List.map url_encode
  |> String.concat "/"

(* --- Host construction --- *)

(* The base URL and Host header value for an endpoint: [base_url] as given
   (path-style), else AWS's for the region. *)
let endpoint_host ~base_url ~bucket:_ ~region =
  match base_url with
  | Some url ->
      let host, port = Http_client.parse_base_url url in
      let host = if port = 80 || port = 443 then host else Printf.sprintf "%s:%d" host port in
      (url, host)
  | None ->
      let host = Printf.sprintf "s3.%s.amazonaws.com" region in
      ("http://" ^ host, host)

(* An S3 error response, readably: "AccessDenied: Access Denied (HTTP 403)",
   from the <Code> and <Message> of its XML body; just the status when the
   body is something else. *)
let describe_error status body =
  match extract_xml_all "Code" body, extract_xml_all "Message" body with
  | code :: _, message :: _ -> Printf.sprintf "%s: %s (HTTP %d)" code message status
  | code :: _, [] -> Printf.sprintf "%s (HTTP %d)" code status
  | [], _ -> Printf.sprintf "HTTP %d" status

(* --- Public API --- *)

(* All (key, etag) pairs under [prefix], following continuation tokens.
   Raises on any failure: an incomplete listing must never be mistaken for
   "these objects were deleted". *)
let list_objects ~env ~base_url ~bucket ~prefix ~region ~access_key ~secret_key =
  let url, host = endpoint_host ~base_url ~bucket ~region in
  let path = "/" ^ bucket ^ "/" in
  let object_of contents = (first_xml "Key" contents, first_xml "ETag" contents) in
  let fetch token =
    let continuation =
      match token with
      | Some t -> [ ("continuation-token", t) ]
      | None -> []
    in
    (* SigV4 wants sorted query params *)
    let params = List.sort compare ([ ("list-type", "2"); ("prefix", prefix) ] @ continuation) in
    let headers =
      auth_headers ~access_key ~secret_key ~region ~host ~datetime:(utc_datetime ()) ~path
        ~query_params:params ()
    in
    match Http_client.get ~env ~base_url:url ~path:(path ^ "?" ^ query_string params) ~headers with
    | 200, body -> body
    | status, body -> failwith (Printf.sprintf "S3 list %s/%s: %s" bucket prefix (describe_error status body))
  in
  let rec pages token found =
    let body = fetch token in
    let found = List.rev_append (List.map object_of (extract_xml_all "Contents" body)) found in
    let truncated = first_xml "IsTruncated" body = "true" in
    match truncated, extract_xml_all "NextContinuationToken" body with
    | false, _ -> List.rev found
    | true, next :: _ -> pages (Some next) found
    | true, [] -> failwith "S3 list: truncated without continuation token"
  in
  pages None []
  |> List.filter (fun (key, _) -> Filename.check_suffix key ".pdf")

let get_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key ~dest_path =
  let url, host = endpoint_host ~base_url ~bucket ~region in
  let path = "/" ^ bucket ^ "/" ^ encode_key key in
  let headers =
    auth_headers ~access_key ~secret_key ~region ~host ~datetime:(utc_datetime ()) ~path ~query_params:[] ()
  in
  (* Stream into a .part file, then rename: a failed or truncated download
     never leaves a file that would later be mistaken for the object. *)
  let part = dest_path ^ ".part" in
  match Http_client.get_to_file ~env ~base_url:url ~path ~headers ~dest:part with
  | exception e ->
      (try Sys.remove part with Sys_error _ -> ());
      raise e
  | 200, _ ->
      Sys.rename part dest_path
  | status, error ->
      failwith (Printf.sprintf "S3 get %s: %s" key (describe_error status error))

(* Upload the local file [src] as [key], only if no object has that key
   (If-None-Match: *, which S3, R2 and MinIO honour): an upload never
   replaces an existing document.  [sha256]: the file's SHA-256 hex, which
   signs the body.  [`Refused]: S3 said no (permissions, credentials, ...),
   described.  Raises if S3 can't be reached. *)
let put_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key ~src ~sha256 =
  let url, host = endpoint_host ~base_url ~bucket ~region in
  let path = "/" ^ bucket ^ "/" ^ encode_key key in
  let headers =
    auth_headers ~method_:"PUT" ~payload_hash:sha256 ~extra:[ ("if-none-match", "*") ]
      ~access_key ~secret_key ~region ~host ~datetime:(utc_datetime ()) ~path ~query_params:[] ()
  in
  match Http_client.put_file ~env ~base_url:url ~path ~headers ~src with
  | (200 | 201), _ -> `Created
  | 412, _ -> `Exists
  | status, error -> `Refused (describe_error status error)
