(* S3 HTTP client — AWS Signature Version 4, path-style, plain HTTP.
   Credentials: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY.
   Works with AWS S3 and any S3-compatible service. *)

(* --- Crypto helpers (digestif) --- *)

let sha256_hex s =
  let module H = Digestif.SHA256 in
  H.to_hex (H.digest_string s)

let hmac_sha256_raw ~key data =
  let module H = Digestif.SHA256 in
  H.to_raw_string (H.hmac_string ~key data)

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf

(* --- URL percent-encoding (unreserved chars: RFC 3986) --- *)

let url_encode s =
  let buf = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | 'A'..'Z' | 'a'..'z' | '0'..'9' | '-' | '_' | '.' | '~' ->
      Buffer.add_char buf c
    | _ ->
      Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))
  ) s;
  Buffer.contents buf

(* --- UTC datetime --- *)

let utc_datetime () =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d%02d%02dT%02d%02d%02dZ"
    (1900 + t.tm_year) (t.tm_mon + 1) t.tm_mday
    t.tm_hour t.tm_min t.tm_sec

(* --- AWS Signature V4 --- *)

(* Returns the Authorization header value for a request. *)
let sign_v4 ?(payload_hash = sha256_hex "") ~access_key ~secret_key ~region ~service
    ~datetime ~method_ ~path ~query_params ~req_headers () =
  let date = String.sub datetime 0 8 in
  (* Canonical headers: sorted, lowercase name, trimmed value *)
  let all_headers =
    req_headers @
    [("x-amz-content-sha256", payload_hash); ("x-amz-date", datetime)]
    |> List.map (fun (k, v) -> (String.lowercase_ascii k, String.trim v))
    |> List.sort (fun (a, _) (b, _) -> compare a b)
  in
  let canonical_headers =
    List.map (fun (k, v) -> k ^ ":" ^ v ^ "\n") all_headers |> String.concat ""
  in
  let signed_headers =
    List.map fst all_headers |> String.concat ";"
  in
  (* Canonical query string: sorted, URL-encoded *)
  let canonical_qs =
    List.sort (fun (a, _) (b, _) -> compare a b) query_params
    |> List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v)
    |> String.concat "&"
  in
  let canonical_request = String.concat "\n"
    [method_; path; canonical_qs; canonical_headers; signed_headers; payload_hash]
  in
  let credential_scope =
    String.concat "/" [date; region; service; "aws4_request"]
  in
  let string_to_sign = String.concat "\n"
    ["AWS4-HMAC-SHA256"; datetime; credential_scope;
     sha256_hex canonical_request]
  in
  let signing_key =
    hmac_sha256_raw ~key:("AWS4" ^ secret_key) date
    |> (fun k -> hmac_sha256_raw ~key:k region)
    |> (fun k -> hmac_sha256_raw ~key:k service)
    |> (fun k -> hmac_sha256_raw ~key:k "aws4_request")
  in
  let signature = hex_of (hmac_sha256_raw ~key:signing_key string_to_sign) in
  ( Printf.sprintf
      "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
      access_key credential_scope signed_headers signature
  , all_headers )

(* Build the full header list for an authenticated request (GET unless
   [method_] says otherwise; [payload_hash]: SHA-256 hex of the body). *)
let auth_headers ?(method_ = "GET") ?payload_hash ?(extra = [])
    ~access_key ~secret_key ~region ~host ~datetime ~path ~query_params () =
  let (auth, computed) =
    sign_v4 ?payload_hash ~access_key ~secret_key ~region ~service:"s3"
      ~datetime ~method_ ~path ~query_params
      ~req_headers:(("host", host) :: extra) ()
  in
  ("authorization", auth) :: computed

(* Decode the five predefined XML entities. *)
let xml_decode s =
  let replacements = [
    "&amp;",  "&";
    "&lt;",   "<";
    "&gt;",   ">";
    "&quot;", "\"";
    "&apos;", "'";
  ] in
  List.fold_left (fun acc (entity, ch) ->
    let buf   = Buffer.create (String.length acc) in
    let elen  = String.length entity in
    let slen  = String.length acc in
    let i     = ref 0 in
    while !i < slen do
      if !i + elen <= slen && String.sub acc !i elen = entity then begin
        Buffer.add_string buf ch;
        i := !i + elen
      end else begin
        Buffer.add_char buf acc.[!i];
        incr i
      end
    done;
    Buffer.contents buf
  ) s replacements

(* --- XML helpers --- *)

let extract_xml_all tag xml =
  let otag = "<" ^ tag ^ ">" in
  let ctag = "</" ^ tag ^ ">" in
  let olen = String.length otag in
  let clen = String.length ctag in
  let slen = String.length xml in
  let acc  = ref [] in
  let i    = ref 0 in
  while !i + olen <= slen do
    if String.sub xml !i olen = otag then begin
      let start = !i + olen in
      let j = ref start in
      while !j + clen <= slen && String.sub xml !j clen <> ctag do incr j done;
      if !j + clen <= slen then
        acc := xml_decode (String.sub xml start (!j - start)) :: !acc;
      i := !j + clen
    end else incr i
  done;
  List.rev !acc

(* URL-encode an S3 key: encode each path segment but preserve '/' separators. *)
let encode_key key =
  String.split_on_char '/' key
  |> List.map url_encode
  |> String.concat "/"

(* --- Host construction --- *)

(* Returns the Host header value and base_url for a given endpoint and bucket.
   If base_url is provided, use it (path-style).
   Otherwise, derive the AWS virtual-hosted URL from region. *)
let endpoint_host ~base_url ~bucket:_ ~region =
  match base_url with
  | Some url ->
    let host, port = Http_client.parse_base_url url in
    let h = if port = 80 || port = 443 then host
            else Printf.sprintf "%s:%d" host port in
    (url, h)
  | None ->
    let url = Printf.sprintf "http://s3.%s.amazonaws.com" region in
    let host = Printf.sprintf "s3.%s.amazonaws.com" region in
    (url, host)

(* An S3 error response, readably: "AccessDenied: Access Denied (HTTP 403)",
   from the <Code> and <Message> of its XML body; just the status when the
   body is something else. *)
let describe_error status body =
  match extract_xml_all "Code" body, extract_xml_all "Message" body with
  | c :: _, m :: _ -> Printf.sprintf "%s: %s (HTTP %d)" c m status
  | c :: _, []     -> Printf.sprintf "%s (HTTP %d)" c status
  | [], _          -> Printf.sprintf "HTTP %d" status

(* --- Public API --- *)

(* All (key, etag) pairs under [prefix], following continuation tokens.
   Raises on any failure: an incomplete listing must never be mistaken for
   "these objects were deleted". *)
let list_objects ~env ~base_url ~bucket ~prefix ~region ~access_key ~secret_key =
  let (url, host) = endpoint_host ~base_url ~bucket ~region in
  let path = "/" ^ bucket ^ "/" in
  let first xs = match xs with x :: _ -> x | [] -> "" in
  let rec page token acc =
    let qp = [("list-type", "2"); ("prefix", prefix)]
             @ (match token with Some t -> [("continuation-token", t)] | None -> []) in
    let qp = List.sort compare qp in  (* SigV4 wants sorted query params *)
    let hdrs = auth_headers ~access_key ~secret_key ~region ~host
                 ~datetime:(utc_datetime ()) ~path ~query_params:qp () in
    let qs = List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v) qp
             |> String.concat "&" in
    match Http_client.get ~env ~base_url:url ~path:(path ^ "?" ^ qs) ~headers:hdrs with
    | (status, body) when status <> 200 ->
      failwith (Printf.sprintf "S3 list %s/%s: %s" bucket prefix (describe_error status body))
    | (_, body) ->
      let objs = extract_xml_all "Contents" body |> List.map (fun c ->
        (first (extract_xml_all "Key" c), first (extract_xml_all "ETag" c))) in
      let acc = List.rev_append objs acc in
      if first (extract_xml_all "IsTruncated" body) = "true" then
        match extract_xml_all "NextContinuationToken" body with
        | t :: _ -> page (Some t) acc
        | []     -> failwith "S3 list: truncated without continuation token"
      else List.rev acc
  in
  page None []
  |> List.filter (fun (k, _) -> Filename.check_suffix k ".pdf")

let get_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key ~dest_path =
  let datetime = utc_datetime () in
  let (url, host) = endpoint_host ~base_url ~bucket ~region in
  let path = "/" ^ bucket ^ "/" ^ encode_key key in
  let hdrs = auth_headers ~access_key ~secret_key ~region ~host ~datetime ~path
               ~query_params:[] () in
  (* Stream into a .part file, then rename: a failed or truncated download
     never leaves a file that would later be mistaken for the object. *)
  let tmp = dest_path ^ ".part" in
  match Http_client.get_to_file ~env ~base_url:url ~path ~headers:hdrs ~dest:tmp with
  | exception e -> (try Sys.remove tmp with Sys_error _ -> ()); raise e
  | (200, _) -> Sys.rename tmp dest_path
  | (status, err) ->
    failwith (Printf.sprintf "S3 get %s: %s" key (describe_error status err))

(* Upload the local file [src] as [key], only if no object has that key
   (If-None-Match: *, which S3, R2 and MinIO honour): an upload never
   replaces an existing document.  [sha256]: the file's SHA-256 hex, which
   signs the body.  [`Refused]: S3 said no (permissions, credentials, ...),
   described.  Raises if S3 can't be reached. *)
let put_object ~env ~base_url ~bucket ~key ~region ~access_key ~secret_key ~src ~sha256 =
  let (url, host) = endpoint_host ~base_url ~bucket ~region in
  let path = "/" ^ bucket ^ "/" ^ encode_key key in
  let extra = [("if-none-match", "*")] in
  let hdrs = auth_headers ~method_:"PUT" ~payload_hash:sha256 ~extra
               ~access_key ~secret_key ~region ~host ~datetime:(utc_datetime ()) ~path
               ~query_params:[] () in
  match Http_client.put_file ~env ~base_url:url ~path ~headers:hdrs ~src with
  | (200 | 201), _ -> `Created
  | 412, _ -> `Exists
  | status, err -> `Refused (describe_error status err)
