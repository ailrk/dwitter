(* Minimal HTTP/1.1 client over Eio, for http:// and https:// URLs.
   One request per connection (Connection: close); chunked responses are
   decoded.  TLS uses ocaml-ssl wrapped as an Eio flow, so plain and TLS
   connections share the same request/response code.  No redirects. *)

type url = {
  https  : bool;
  host   : string;
  port   : int;
  prefix : string;   (* path component of the base URL, e.g. "/v1"; "" if none *)
}

let parse_url url =
  let https, rest =
    if String.length url >= 8 && String.sub url 0 8 = "https://"
    then true,  String.sub url 8 (String.length url - 8)
    else if String.length url >= 7 && String.sub url 0 7 = "http://"
    then false, String.sub url 7 (String.length url - 7)
    else false, url
  in
  let authority, prefix = match String.index_opt rest '/' with
    | Some i -> String.sub rest 0 i, String.sub rest i (String.length rest - i)
    | None   -> rest, ""
  in
  (* "/v1/" and "/v1" are the same prefix *)
  let prefix =
    if String.length prefix > 0 && prefix.[String.length prefix - 1] = '/'
    then String.sub prefix 0 (String.length prefix - 1) else prefix in
  let default_port = if https then 443 else 80 in
  let host, port = match String.split_on_char ':' authority with
    | [host; port_s] ->
      (match int_of_string_opt port_s with
       | Some p -> host, p
       | None   -> failwith ("Malformed port in URL: " ^ url))
    | [host] -> host, default_port
    | _      -> failwith ("Malformed URL: " ^ url)
  in
  { https; host; port; prefix }

(* (host, port) of a base URL; the path component is ignored. *)
let parse_base_url url = let u = parse_url url in u.host, u.port


exception Http_error of int * string

let () = Printexc.register_printer (function
  | Http_error (code, body) -> Some (Printf.sprintf "HTTP %d: %s" code body)
  | _ -> None)


(* --- Connecting --- *)

let resolve host =
  Eio_unix.run_in_systhread (fun () ->
    Unix.getaddrinfo host "" [Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
                              Unix.AI_FAMILY   Unix.PF_INET])
  |> List.filter_map (function
    | { Unix.ai_addr = Unix.ADDR_INET (a, _); _ } -> Some a
    | _ -> None)

(* Try each resolved address; re-raise the last connect error. *)
let connect_any host connect_one =
  let rec go last = function
    | [] ->
      (match last with
       | Some e -> raise e
       | None   -> failwith ("Cannot resolve host: " ^ host))
    | a :: rest ->
      match connect_one a with
      | flow -> flow
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> go (Some e) rest
  in
  go None (resolve host)

let tcp_connect ~sw ~env host port =
  connect_any host (fun a ->
    let raw = Unix.string_of_inet_addr a |> String.split_on_char '.'
              |> List.map (fun n -> Char.chr (int_of_string n))
              |> List.to_seq |> String.of_seq in
    (Eio.Net.connect ~sw (Eio.Stdenv.net env)
       (`Tcp (Eio.Net.Ipaddr.of_raw raw, port)) :> Eio.Flow.two_way_ty Eio.Resource.t))

(* TLS over a blocking Unix socket; every SSL call runs in a systhread so
   the event loop never blocks.  Exposed as an Eio two-way flow. *)
module Tls_flow = struct
  type t = { ssl : Ssl.socket }

  let read_methods = []

  let single_read t buf =
    let len = Cstruct.length buf in
    let n = Eio_unix.run_in_systhread (fun () ->
      let b = Bytes.create len in
      match Ssl.read t.ssl b 0 len with
      | n -> Cstruct.blit_from_bytes b 0 buf 0 n; n
      | exception Ssl.Read_error (Ssl.Error_zero_return | Ssl.Error_syscall) -> 0)
    in
    if n = 0 then raise End_of_file else n

  let single_write t bufs =
    let s = Cstruct.copyv bufs in
    Eio_unix.run_in_systhread (fun () ->
      let b = Bytes.unsafe_of_string s in
      let rec go off =
        if off < Bytes.length b then
          go (off + Ssl.write t.ssl b off (Bytes.length b - off))
      in
      go 0);
    String.length s

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown _ _ = ()
end

let tls_handler = Eio.Flow.Pi.two_way (module Tls_flow)

let ssl_context = lazy (
  Ssl.init ();
  let ctx = Ssl.create_context Ssl.TLSv1_2 Ssl.Client_context in
  Ssl.set_verify ctx [Ssl.Verify_peer] None;
  (* Nix-style environments point at the CA bundle through these. *)
  let bundle = List.find_map (fun v ->
    match Sys.getenv_opt v with Some f when Sys.file_exists f -> Some f | _ -> None)
    ["SSL_CERT_FILE"; "NIX_SSL_CERT_FILE"] in
  (match bundle with
   | Some f -> Ssl.load_verify_locations ctx f ""
   | None   -> ignore (Ssl.set_default_verify_paths ctx));
  ctx)

let tls_connect ~sw host port =
  let ctx = Lazy.force ssl_context in
  connect_any host (fun a ->
    let ssl = Eio_unix.run_in_systhread (fun () ->
      let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      try
        Unix.connect sock (Unix.ADDR_INET (a, port));
        let ssl = Ssl.embed_socket sock ctx in
        Ssl.set_client_SNI_hostname ssl host;
        Ssl.set_host ssl host;   (* verify the certificate is for [host] *)
        (try Ssl.connect ssl with Ssl.Connection_error _ ->
           (* OpenSSL's error text is often empty; the verify result says why
              (e.g. 10 = expired, 62 = hostname mismatch; see `man openssl-verify`) *)
           failwith (Printf.sprintf "TLS handshake with %s failed (certificate verify result %d)"
                       host (Ssl.get_verify_result ssl)));
        ssl
      with e -> Unix.close sock; raise e)
    in
    Eio.Switch.on_release sw (fun () ->
      (try Ssl.shutdown ssl with _ -> ());
      Unix.close (Ssl.file_descr_of_socket ssl));
    (Eio.Resource.T ({ Tls_flow.ssl }, tls_handler)
     :> Eio.Flow.two_way_ty Eio.Resource.t))

let connect ~sw ~env (u : url) =
  if u.https then tls_connect ~sw u.host u.port
  else tcp_connect ~sw ~env u.host u.port

(* --- Response parsing --- *)

let read_status reader =
  match String.split_on_char ' ' (Eio.Buf_read.line reader) with
  | _ :: code :: _ -> (try int_of_string (String.trim code) with _ -> 0)
  | _ -> 0

(* Read headers: whether the body is chunked, its Content-Length, and all
   headers (names lowercased, values as sent — a Location is case-sensitive). *)
let parse_headers reader =
  let chunked = ref false in
  let length  = ref None in
  let all     = ref [] in
  let rec loop () =
    let line = String.trim (Eio.Buf_read.line reader) in
    if line <> "" then begin
      (match String.index_opt line ':' with
       | Some i ->
         let k = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
         let v = String.trim (String.sub line (i + 1) (String.length line - i - 1)) in
         all := (k, v) :: !all;
         if k = "transfer-encoding" && String.lowercase_ascii v = "chunked" then chunked := true
         else if k = "content-length" then length := int_of_string_opt v
       | None -> ());
      loop ()
    end
  in
  loop ();
  (!chunked, !length, List.rev !all)

(* Decode one chunk.  Returns None on the terminal zero-size chunk. *)
(* The body ended before it was complete: the connection dropped mid-response.
   Distinct from other failures so callers can treat it as a bad response
   rather than an unreachable server. *)
exception Truncated of string

let () = Printexc.register_printer (function
  | Truncated m -> Some ("response truncated: " ^ m)
  | _ -> None)

let read_one_chunk reader =
  let size_line = String.trim (Eio.Buf_read.line reader) in
  let hex = match String.split_on_char ';' size_line with
    | h :: _ -> String.trim h | [] -> size_line in
  match int_of_string_opt ("0x" ^ hex) with
  | Some 0 -> None
  | None -> raise (Truncated (Printf.sprintf "malformed chunk size %S" size_line))
  | Some size ->
    let data = Eio.Buf_read.take size reader in
    ignore (Eio.Buf_read.line reader);  (* trailing CRLF *)
    Some data

(* Feed the body to [on_data] piece by piece until it ends.  A body that
   ends early — before its Content-Length, or before the terminating zero-size
   chunk — raises [Truncated], so a truncated response is never taken for a
   complete one. *)
let iter_body reader ~chunked ~length ~on_data =
  if chunked then begin
    let received = ref 0 in
    let rec go () = match read_one_chunk reader with
      | Some d -> received := !received + String.length d; on_data d; go ()
      | None   -> ()
    in
    try go () with End_of_file ->
      raise (Truncated (Printf.sprintf
        "connection closed after %d bytes, before the final chunk" !received))
  end else begin
    let remaining = ref (Option.value length ~default:max_int) in
    let rec go () =
      if !remaining > 0 then
        match Eio.Buf_read.ensure reader 1 with
        | () ->
          let d = Eio.Buf_read.peek reader |> Cstruct.to_string in
          let d = if String.length d > !remaining then String.sub d 0 !remaining else d in
          Eio.Buf_read.consume reader (String.length d);
          remaining := !remaining - String.length d;
          on_data d; go ()
        | exception End_of_file ->
          (match length with
           | Some n -> raise (Truncated (Printf.sprintf "got %d of %d bytes"
                                           (n - !remaining) n))
           | None -> ())
    in
    go ()
  end

(* --- Content-Encoding ---
   A body arrives as sent: compressed if the server chose to, which some do
   even when the request didn't offer it.  gzip and deflate are decoded as
   they stream in; any other encoding is an error, never parsed as is. *)

module type INFLATE = sig
  type decoder
  val decode  : decoder -> [ `Await of decoder | `Flush of decoder | `End of decoder | `Malformed of string ]
  val src     : decoder -> De.bigstring -> int -> int -> decoder
  val flush   : decoder -> decoder
  val dst_rem : decoder -> int
end

(* A sink for compressed chunks that passes the decoded bytes to [on_data];
   [finish] checks the stream ended where it should.  Input is handed to
   the decoder in [De.io_buffer_size] blocks, as its own channel source
   does: it mis-decodes input split much finer (a server sending a byte per
   chunk). *)
module Inflate (D : INFLATE) = struct
  let sink (d0 : D.decoder) ~o ~on_data =
    let d = ref d0 and ended = ref false and got_input = ref false in
    let pending = Buffer.create De.io_buffer_size in
    let i = De.bigstring_create De.io_buffer_size in
    let emit dec =
      let n = De.io_buffer_size - D.dst_rem dec in
      if n > 0 then on_data (String.init n (Bigarray.Array1.unsafe_get o)) in
    let rec run dec = match D.decode dec with
      | `Await dec -> dec
      | `Flush dec -> emit dec; run (D.flush dec)
      | `End dec   -> emit dec; ended := true; dec
      | `Malformed e -> failwith ("bad compressed body: " ^ e) in
    (* the first [n] pending bytes, as one input block *)
    let give n =
      let block = Buffer.sub pending 0 n in
      let rest = Buffer.sub pending n (Buffer.length pending - n) in
      Buffer.clear pending; Buffer.add_string pending rest;
      String.iteri (Bigarray.Array1.unsafe_set i) block;
      if not !ended then d := run (D.src !d i 0 n) in
    let feed s =
      if s <> "" then got_input := true;
      Buffer.add_string pending s;
      while Buffer.length pending >= De.io_buffer_size do give De.io_buffer_size done in
    let finish () =
      if Buffer.length pending > 0 then give (Buffer.length pending);
      if !got_input && not !ended then begin
        d := run (D.src !d i 0 0);   (* end of input *)
        if not !ended then raise (Truncated "compressed body ended early")
      end in
    feed, finish
end

module Gunzip  = Inflate (Gz.Inf)
module Inflate_zlib = Inflate (Zl.Inf)

(* The body stream [iter], decoded per the response's Content-Encoding. *)
let decode_body headers iter =
  let coding = String.lowercase_ascii (String.trim
                 (Option.value ~default:"" (List.assoc_opt "content-encoding" headers))) in
  let inflating sink = fun ~on_data ->
    let o = De.bigstring_create De.io_buffer_size in
    let feed, finish = sink ~o ~on_data in
    iter ~on_data:feed;
    finish () in
  match coding with
  | "" | "identity" -> iter
  | "gzip" | "x-gzip" ->
    inflating (fun ~o -> Gunzip.sink (Gz.Inf.decoder `Manual ~o) ~o)
  | "deflate" ->
    inflating (fun ~o -> Inflate_zlib.sink
                  (Zl.Inf.decoder `Manual ~o ~allocate:(fun bits -> De.make_window ~bits)) ~o)
  | c -> fun ~on_data:_ -> failwith ("unsupported Content-Encoding: " ^ c)

(* Split a body stream into trimmed, non-empty lines. *)
let line_splitter ~on_line =
  let pending = Buffer.create 512 in
  let emit l = let l = String.trim l in if l <> "" then on_line l in
  let feed d =
    Buffer.add_string pending d;
    let parts = String.split_on_char '\n' (Buffer.contents pending) in
    match List.rev parts with
    | [] -> ()
    | last :: rev_rest ->
      Buffer.clear pending;
      Buffer.add_string pending last;
      List.iter emit (List.rev rev_rest)
  in
  let finish () = emit (Buffer.contents pending) in
  feed, finish

(* --- Requests --- *)

(* Send one request; hand the status and body stream to [k].
   Runs in its own switch so the connection is closed on return. *)
(* [body_file]: send that file's contents as the body (streamed, not read
   into memory) instead of [body]. *)
let request ~env ?timeout ?body_file ~meth (u : url) ~path ~headers ~body k =
  Eio.Switch.run @@ fun sw ->
  let run () =
    let flow = connect ~sw ~env u in
    let host_hdr =
      if (u.https && u.port = 443) || (not u.https && u.port = 80) then u.host
      else Printf.sprintf "%s:%d" u.host u.port in
    let length = match body_file with
      | Some f -> (Unix.stat f).st_size
      | None   -> String.length body in
    let hdrs =
      [("Host", host_hdr); ("Connection", "close")]
      @ (if length = 0 && meth = "GET" then []
         else [("Content-Length", string_of_int length)])
      @ headers in
    let head =
      Printf.sprintf "%s %s HTTP/1.1\r\n%s\r\n" meth path
        (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") hdrs)) in
    Eio.Flow.copy_string head flow;
    (match body_file with
     | None   -> Eio.Flow.copy_string body flow
     | Some f -> Eio.Path.with_open_in Eio.Path.(Eio.Stdenv.fs env / f)
                   (fun src -> Eio.Flow.copy src flow));
    let reader = Eio.Buf_read.of_flow flow ~max_size:(256 * 1024 * 1024) in
    let status  = read_status reader in
    let chunked, length, resp_headers = parse_headers reader in
    k status resp_headers (decode_body resp_headers (iter_body reader ~chunked ~length))
  in
  match timeout with
  | None -> run ()
  | Some s ->
    let clock = Eio.Stdenv.clock env in
    match Eio.Fiber.first (fun () -> Some (run ())) (fun () -> Eio.Time.sleep clock s; None) with
    | Some v -> v
    | None   -> failwith (Printf.sprintf "%s %s%s: timeout after %.0fs" meth u.host path s)

let collect iter =
  let buf = Buffer.create 4096 in
  iter ~on_data:(Buffer.add_string buf);
  Buffer.contents buf

(* GET [path] on [base_url]'s host.  Returns (status, body); never raises on
   an HTTP error status (callers like S3 inspect it). *)
let get ~env ~base_url ~path ~headers =
  request ~env ~meth:"GET" (parse_url base_url) ~path ~headers ~body:""
    (fun status _ iter -> (status, collect iter))

(* GET [path] on [base_url]'s host, streaming a 2xx body into the local
   file [dest] without holding it in memory.  On another status
   nothing is written; returns the status and (the start of) the error body. *)
let get_to_file ~env ~base_url ~path ~headers ~dest =
  request ~env ~meth:"GET" (parse_url base_url) ~path ~headers ~body:""
    (fun status _ iter ->
      if status < 200 || status >= 300 then (status, Util.utf8_prefix (collect iter) 300)
      else begin
        Eio.Path.with_open_out ~create:(`Or_truncate 0o644)
          Eio.Path.(Eio.Stdenv.fs env / dest)
          (fun out -> iter ~on_data:(fun d -> Eio.Flow.copy_string d out));
        (status, "")
      end)

(* PUT the file [src] to [path] on [base_url]'s host, streamed.  Returns
   (status, the start of the response body). *)
let put_file ~env ~base_url ~path ~headers ~src =
  request ~env ~timeout:3600.0 ~body_file:src ~meth:"PUT" (parse_url base_url) ~path ~headers ~body:""
    (fun status _ iter -> (status, Util.utf8_prefix (collect iter) 300))

(* --- Fetching arbitrary URLs (feeds, articles) --- *)

let user_agent = "dwitter/0.1 (feed reader)"
let max_redirects = 5

(* "https://host:port/a/b?q" -> ("https://host:port", "/a/b?q"): the path is
   kept exactly as given (trailing slash and query included). *)
let url_parts url =
  let after_scheme = match String.index_opt url ':' with
    | Some i when i + 2 < String.length url && String.sub url i 3 = "://" -> i + 3
    | _ -> 0 in
  match String.index_from_opt url after_scheme '/' with
  | Some j -> String.sub url 0 j, String.sub url j (String.length url - j)
  | None   -> url, "/"

(* A Location header resolved against the URL that returned it. *)
let resolve_location ~base loc =
  if String.starts_with ~prefix:"http://" loc || String.starts_with ~prefix:"https://" loc then loc
  else
    let origin, path = url_parts base in
    if String.starts_with ~prefix:"//" loc then
      (if String.starts_with ~prefix:"https:" base then "https:" else "http:") ^ loc
    else if String.starts_with ~prefix:"/" loc then origin ^ loc
    else
      let path = match String.index_opt path '?' with Some i -> String.sub path 0 i | None -> path in
      let dir = match String.rindex_opt path '/' with Some i -> String.sub path 0 (i + 1) | None -> "/" in
      origin ^ dir ^ loc

(* GET [url], following up to [max_redirects] redirects.  Returns the final
   status, response headers, body and the URL that produced them (relative
   links in the body resolve against it).  Raises on network errors, a
   timeout, or a redirect loop; an HTTP error status is returned, not raised. *)
let fetch_url ~env ?(headers = []) ?(timeout = 60.0) url =
  let rec go url n =
    let origin, path = url_parts url in
    let status, hdrs, body =
      request ~env ~timeout ~meth:"GET" (parse_url origin) ~path
        ~headers:(("User-Agent", user_agent) :: headers) ~body:""
        (fun status hdrs iter -> (status, hdrs, collect iter)) in
    match status, List.assoc_opt "location" hdrs with
    | (301 | 302 | 303 | 307 | 308), Some loc ->
      if n >= max_redirects then failwith ("too many redirects: " ^ url)
      else go (resolve_location ~base:url (String.trim loc)) (n + 1)
    | _ -> (status, hdrs, body, url)
  in
  go url 0

let llm_timeout = 600.0

(* POST JSON to [base_url]'s prefix ^ [path]; returns the body.
   Raises Http_error on a non-2xx status. *)
let post ~env ~base_url ~path ~headers ~body =
  let u = parse_url base_url in
  request ~env ~timeout:llm_timeout ~meth:"POST" u ~path:(u.prefix ^ path)
    ~headers:(("Content-Type", "application/json") :: headers) ~body
    (fun status _ iter ->
      let b = collect iter in
      if status < 200 || status >= 300 then raise (Http_error (status, Util.utf8_prefix (String.trim b) 300));
      b)

(* Like [post], but streams the response body line by line into [on_line]. *)
let post_stream ~env ~base_url ~path ~headers ~body ~on_line =
  let u = parse_url base_url in
  request ~env ~timeout:llm_timeout ~meth:"POST" u ~path:(u.prefix ^ path)
    ~headers:(("Content-Type", "application/json") :: headers) ~body
    (fun status _ iter ->
      if status < 200 || status >= 300 then
        raise (Http_error (status, Util.utf8_prefix (String.trim (collect iter)) 300));
      let feed, finish = line_splitter ~on_line in
      iter ~on_data:feed;
      finish ())
