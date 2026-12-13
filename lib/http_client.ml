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

(* [s] without [prefix], if it starts with it. *)
let strip_prefix prefix s =
  if String.starts_with ~prefix s then Some (String.sub s (String.length prefix) (String.length s - String.length prefix))
  else None

let parse_url url =
  let https, rest =
    match strip_prefix "https://" url, strip_prefix "http://" url with
    | Some rest, _ -> (true, rest)
    | None, Some rest -> (false, rest)
    | None, None -> (false, url)
  in
  let authority, prefix =
    match String.index_opt rest '/' with
    | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    | None -> (rest, "")
  in
  (* "/v1/" and "/v1" are the same prefix *)
  let prefix =
    if prefix <> "" && prefix.[String.length prefix - 1] = '/' then String.sub prefix 0 (String.length prefix - 1)
    else prefix
  in
  let host, port =
    match String.split_on_char ':' authority with
    | [ host; port ] ->
        (match int_of_string_opt port with
         | Some p -> (host, p)
         | None -> failwith ("Malformed port in URL: " ^ url))
    | [ host ] -> (host, if https then 443 else 80)
    | _ -> failwith ("Malformed URL: " ^ url)
  in
  { https; host; port; prefix }

(* (host, port) of a base URL; the path component is ignored. *)
let parse_base_url url =
  let u = parse_url url in
  (u.host, u.port)

exception Http_error of int * string

let () =
  Printexc.register_printer (function
    | Http_error (code, body) -> Some (Printf.sprintf "HTTP %d: %s" code body)
    | _ -> None)

(* --- Connecting --- *)

let resolve host =
  let hints = [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM; Unix.AI_FAMILY Unix.PF_INET ] in
  let address = function
    | { Unix.ai_addr = Unix.ADDR_INET (a, _); _ } -> Some a
    | _ -> None
  in
  Eio_unix.run_in_systhread (fun () -> Unix.getaddrinfo host "" hints)
  |> List.filter_map address

(* Try each resolved address; re-raise the last connect error. *)
let connect_any host connect_one =
  let rec go last = function
    | [] ->
        (match last with
         | Some e -> raise e
         | None -> failwith ("Cannot resolve host: " ^ host))
    | address :: rest ->
        (match connect_one address with
         | flow -> flow
         | exception (Eio.Cancel.Cancelled _ as e) -> raise e
         | exception e -> go (Some e) rest)
  in
  go None (resolve host)

(* An IPv4 address as Eio wants it: its four bytes. *)
let raw_ipv4 address =
  Unix.string_of_inet_addr address
  |> String.split_on_char '.'
  |> List.map (fun n -> Char.chr (int_of_string n))
  |> List.to_seq
  |> String.of_seq

let tcp_connect ~sw ~env host port =
  let connect address =
    let endpoint = `Tcp (Eio.Net.Ipaddr.of_raw (raw_ipv4 address), port) in
    (Eio.Net.connect ~sw (Eio.Stdenv.net env) endpoint :> Eio.Flow.two_way_ty Eio.Resource.t)
  in
  connect_any host connect

(* TLS over a blocking Unix socket; every SSL call runs in a systhread so
   the event loop never blocks.  Exposed as an Eio two-way flow. *)
module Tls_flow = struct
  type t = { ssl : Ssl.socket }

  let read_methods = []

  let single_read t buf =
    let len = Cstruct.length buf in
    let read () =
      let bytes = Bytes.create len in
      match Ssl.read t.ssl bytes 0 len with
      | n ->
          Cstruct.blit_from_bytes bytes 0 buf 0 n;
          n
      | exception Ssl.Read_error (Ssl.Error_zero_return | Ssl.Error_syscall) -> 0
    in
    match Eio_unix.run_in_systhread read with
    | 0 -> raise End_of_file
    | n -> n

  let single_write t bufs =
    let data = Cstruct.copyv bufs in
    let bytes = Bytes.unsafe_of_string data in
    let rec write_from offset =
      if offset < Bytes.length bytes then
        write_from (offset + Ssl.write t.ssl bytes offset (Bytes.length bytes - offset))
    in
    Eio_unix.run_in_systhread (fun () -> write_from 0);
    String.length data

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown _ _ = ()
end

let tls_handler = Eio.Flow.Pi.two_way (module Tls_flow)

let ssl_context =
  lazy
    (Ssl.init ();
     let ctx = Ssl.create_context Ssl.TLSv1_2 Ssl.Client_context in
     Ssl.set_verify ctx [ Ssl.Verify_peer ] None;
     (* Nix-style environments point at the CA bundle through these. *)
     let existing name =
       match Sys.getenv_opt name with
       | Some file when Sys.file_exists file -> Some file
       | _ -> None
     in
     (match List.find_map existing [ "SSL_CERT_FILE"; "NIX_SSL_CERT_FILE" ] with
      | Some bundle -> Ssl.load_verify_locations ctx bundle ""
      | None -> ignore (Ssl.set_default_verify_paths ctx));
     ctx)

(* A TLS session with [host] at [address], its certificate verified. *)
let tls_session ctx host port address =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let handshake ssl =
    try Ssl.connect ssl with
    | Ssl.Connection_error _ ->
        (* OpenSSL's error text is often empty; the verify result says why
           (e.g. 10 = expired, 62 = hostname mismatch; see `man openssl-verify`) *)
        failwith
          (Printf.sprintf "TLS handshake with %s failed (certificate verify result %d)"
             host (Ssl.get_verify_result ssl))
  in
  try
    Unix.connect sock (Unix.ADDR_INET (address, port));
    let ssl = Ssl.embed_socket sock ctx in
    Ssl.set_client_SNI_hostname ssl host;
    Ssl.set_host ssl host;   (* verify the certificate is for [host] *)
    handshake ssl;
    ssl
  with e ->
    Unix.close sock;
    raise e

let tls_connect ~sw host port =
  let ctx = Lazy.force ssl_context in
  let connect address =
    let ssl = Eio_unix.run_in_systhread (fun () -> tls_session ctx host port address) in
    Eio.Switch.on_release sw (fun () ->
      (try Ssl.shutdown ssl with _ -> ());
      Unix.close (Ssl.file_descr_of_socket ssl));
    (Eio.Resource.T ({ Tls_flow.ssl }, tls_handler) :> Eio.Flow.two_way_ty Eio.Resource.t)
  in
  connect_any host connect

let connect ~sw ~env (u : url) =
  if u.https then tls_connect ~sw u.host u.port else tcp_connect ~sw ~env u.host u.port

(* --- Response parsing --- *)

let read_status reader =
  match String.split_on_char ' ' (Eio.Buf_read.line reader) with
  | _ :: code :: _ -> Option.value ~default:0 (int_of_string_opt (String.trim code))
  | _ -> 0

type head = {
  chunked : bool;
  length  : int option;                (* Content-Length *)
  headers : (string * string) list;    (* names lowercased, values as sent: a Location is case-sensitive *)
}

(* The headers, up to the blank line. *)
let parse_headers reader =
  let rec lines found =
    match String.trim (Eio.Buf_read.line reader) with
    | "" -> List.rev found
    | line ->
        (match String.index_opt line ':' with
         | Some i ->
             let name = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
             let value = String.trim (String.sub line (i + 1) (String.length line - i - 1)) in
             lines ((name, value) :: found)
         | None -> lines found)
  in
  let headers = lines [] in
  let header name = List.assoc_opt name headers in
  { chunked = Option.map String.lowercase_ascii (header "transfer-encoding") = Some "chunked"
  ; length  = Option.bind (header "content-length") int_of_string_opt
  ; headers
  }

(* The body ended before it was complete: the connection dropped mid-response.
   Distinct from other failures so callers can treat it as a bad response
   rather than an unreachable server. *)
exception Truncated of string

let () =
  Printexc.register_printer (function
    | Truncated m -> Some ("response truncated: " ^ m)
    | _ -> None)

(* Decode one chunk.  Returns None on the terminal zero-size chunk. *)
let read_one_chunk reader =
  let size_line = String.trim (Eio.Buf_read.line reader) in
  let hex =
    match String.split_on_char ';' size_line with
    | h :: _ -> String.trim h
    | [] -> size_line
  in
  match int_of_string_opt ("0x" ^ hex) with
  | Some 0 -> None
  | None -> raise (Truncated (Printf.sprintf "malformed chunk size %S" size_line))
  | Some size ->
      let data = Eio.Buf_read.take size reader in
      ignore (Eio.Buf_read.line reader);   (* trailing CRLF *)
      Some data

let iter_chunked reader ~on_data =
  let rec go received =
    match read_one_chunk reader with
    | Some data ->
        on_data data;
        go (received + String.length data)
    | None -> ()
    | exception End_of_file ->
        raise (Truncated (Printf.sprintf "connection closed after %d bytes, before the final chunk" received))
  in
  go 0

let iter_sized reader ~length ~on_data =
  let next remaining =
    let data = Cstruct.to_string (Eio.Buf_read.peek reader) in
    let data = if String.length data > remaining then String.sub data 0 remaining else data in
    Eio.Buf_read.consume reader (String.length data);
    data
  in
  let rec go remaining =
    if remaining > 0 then
      match Eio.Buf_read.ensure reader 1 with
      | () ->
          let data = next remaining in
          on_data data;
          go (remaining - String.length data)
      | exception End_of_file ->
          (match length with
           | Some n -> raise (Truncated (Printf.sprintf "got %d of %d bytes" (n - remaining) n))
           | None -> ())
  in
  go (Option.value length ~default:max_int)

(* Feed the body to [on_data] piece by piece until it ends.  A body that
   ends early — before its Content-Length, or before the terminating zero-size
   chunk — raises [Truncated], so a truncated response is never taken for a
   complete one. *)
let iter_body reader (head : head) ~on_data =
  if head.chunked then iter_chunked reader ~on_data else iter_sized reader ~length:head.length ~on_data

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
  let sink (initial : D.decoder) ~o ~on_data =
    let decoder = ref initial in
    let ended = ref false in
    let got_input = ref false in
    let pending = Buffer.create De.io_buffer_size in
    let input = De.bigstring_create De.io_buffer_size in
    let emit dec =
      let n = De.io_buffer_size - D.dst_rem dec in
      if n > 0 then on_data (String.init n (Bigarray.Array1.unsafe_get o))
    in
    let rec run dec =
      match D.decode dec with
      | `Await dec -> dec
      | `Flush dec ->
          emit dec;
          run (D.flush dec)
      | `End dec ->
          emit dec;
          ended := true;
          dec
      | `Malformed e -> failwith ("bad compressed body: " ^ e)
    in
    (* the first [n] pending bytes, as one input block *)
    let give n =
      let block = Buffer.sub pending 0 n in
      let rest = Buffer.sub pending n (Buffer.length pending - n) in
      Buffer.clear pending;
      Buffer.add_string pending rest;
      String.iteri (Bigarray.Array1.unsafe_set input) block;
      if not !ended then decoder := run (D.src !decoder input 0 n)
    in
    let rec give_full_blocks () =
      if Buffer.length pending >= De.io_buffer_size then begin
        give De.io_buffer_size;
        give_full_blocks ()
      end
    in
    let feed data =
      if data <> "" then got_input := true;
      Buffer.add_string pending data;
      give_full_blocks ()
    in
    let finish () =
      if Buffer.length pending > 0 then give (Buffer.length pending);
      if !got_input && not !ended then begin
        decoder := run (D.src !decoder input 0 0);   (* end of input *)
        if not !ended then raise (Truncated "compressed body ended early")
      end
    in
    (feed, finish)
end

module Gunzip = Inflate (Gz.Inf)
module Inflate_zlib = Inflate (Zl.Inf)

(* The body stream [iter], decoded per the response's Content-Encoding. *)
let decode_body headers iter =
  let coding =
    List.assoc_opt "content-encoding" headers
    |> Option.value ~default:""
    |> String.trim
    |> String.lowercase_ascii
  in
  let inflating sink ~on_data =
    let o = De.bigstring_create De.io_buffer_size in
    let feed, finish = sink ~o ~on_data in
    iter ~on_data:feed;
    finish ()
  in
  let gunzip ~o = Gunzip.sink (Gz.Inf.decoder `Manual ~o) ~o in
  let inflate ~o = Inflate_zlib.sink (Zl.Inf.decoder `Manual ~o ~allocate:(fun bits -> De.make_window ~bits)) ~o in
  match coding with
  | "" | "identity" -> iter
  | "gzip" | "x-gzip" -> inflating gunzip
  | "deflate" -> inflating inflate
  | other -> fun ~on_data:_ -> failwith ("unsupported Content-Encoding: " ^ other)

(* Split a body stream into trimmed, non-empty lines. *)
let line_splitter ~on_line =
  let pending = Buffer.create 512 in
  let emit line =
    let line = String.trim line in
    if line <> "" then on_line line
  in
  let feed data =
    Buffer.add_string pending data;
    match List.rev (String.split_on_char '\n' (Buffer.contents pending)) with
    | [] -> ()
    | unfinished :: complete ->
        Buffer.clear pending;
        Buffer.add_string pending unfinished;
        List.iter emit (List.rev complete)
  in
  let finish () = emit (Buffer.contents pending) in
  (feed, finish)

(* --- Requests --- *)

(* The request's head: its line and headers. *)
let request_head ~meth (u : url) ~path ~headers ~length =
  let default_port = (u.https && u.port = 443) || ((not u.https) && u.port = 80) in
  let host = if default_port then u.host else Printf.sprintf "%s:%d" u.host u.port in
  let content_length =
    if length = 0 && meth = "GET" then [] else [ ("Content-Length", string_of_int length) ]
  in
  let lines =
    ([ ("Host", host); ("Connection", "close") ] @ content_length @ headers)
    |> List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n")
    |> String.concat ""
  in
  Printf.sprintf "%s %s HTTP/1.1\r\n%s\r\n" meth path lines

(* Send one request; hand the status, headers and body stream to [k].
   Runs in its own switch so the connection is closed on return.
   [body_file]: send that file's contents as the body (streamed, not read
   into memory) instead of [body]. *)
let request ~env ?timeout ?body_file ~meth (u : url) ~path ~headers ~body k =
  Eio.Switch.run @@ fun sw ->
  let length =
    match body_file with
    | Some file -> (Unix.stat file).st_size
    | None -> String.length body
  in
  let send_body flow =
    match body_file with
    | None -> Eio.Flow.copy_string body flow
    | Some file -> Eio.Path.with_open_in Eio.Path.(Eio.Stdenv.fs env / file) (fun src -> Eio.Flow.copy src flow)
  in
  let run () =
    let flow = connect ~sw ~env u in
    Eio.Flow.copy_string (request_head ~meth u ~path ~headers ~length) flow;
    send_body flow;
    let reader = Eio.Buf_read.of_flow flow ~max_size:(256 * 1024 * 1024) in
    let status = read_status reader in
    let head = parse_headers reader in
    k status head.headers (decode_body head.headers (iter_body reader head))
  in
  let timed_out seconds = failwith (Printf.sprintf "%s %s%s: timeout after %.0fs" meth u.host path seconds) in
  match timeout with
  | None -> run ()
  | Some seconds ->
      let clock = Eio.Stdenv.clock env in
      let late () =
        Eio.Time.sleep clock seconds;
        None
      in
      (match Eio.Fiber.first (fun () -> Some (run ())) late with
       | Some result -> result
       | None -> timed_out seconds)

let collect iter =
  let out = Buffer.create 4096 in
  iter ~on_data:(Buffer.add_string out);
  Buffer.contents out

let is_success status = status >= 200 && status < 300

(* The start of an error body, for a message. *)
let error_start body = Util.utf8_prefix (String.trim body) 300

(* GET [path] on [base_url]'s host.  Returns (status, body); never raises on
   an HTTP error status (callers like S3 inspect it). *)
let get ~env ~base_url ~path ~headers =
  request ~env ~meth:"GET" (parse_url base_url) ~path ~headers ~body:"" (fun status _ iter ->
    (status, collect iter))

(* GET [path] on [base_url]'s host, streaming a 2xx body into the local
   file [dest] without holding it in memory.  On another status
   nothing is written; returns the status and (the start of) the error body. *)
let get_to_file ~env ~base_url ~path ~headers ~dest =
  let save iter =
    Eio.Path.with_open_out ~create:(`Or_truncate 0o644) Eio.Path.(Eio.Stdenv.fs env / dest) (fun out ->
      iter ~on_data:(fun data -> Eio.Flow.copy_string data out))
  in
  request ~env ~meth:"GET" (parse_url base_url) ~path ~headers ~body:"" (fun status _ iter ->
    if is_success status then begin
      save iter;
      (status, "")
    end
    else (status, Util.utf8_prefix (collect iter) 300))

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
  let after_scheme =
    match String.index_opt url ':' with
    | Some i when i + 2 < String.length url && String.sub url i 3 = "://" -> i + 3
    | _ -> 0
  in
  match String.index_from_opt url after_scheme '/' with
  | Some j -> (String.sub url 0 j, String.sub url j (String.length url - j))
  | None -> (url, "/")

(* A Location header resolved against the URL that returned it. *)
let resolve_location ~base location =
  let absolute = String.starts_with ~prefix:"http://" location || String.starts_with ~prefix:"https://" location in
  let origin, path = url_parts base in
  (* the directory of the base's path, for a relative location *)
  let directory () =
    let path =
      match String.index_opt path '?' with
      | Some i -> String.sub path 0 i
      | None -> path
    in
    match String.rindex_opt path '/' with
    | Some i -> String.sub path 0 (i + 1)
    | None -> "/"
  in
  if absolute then location
  else if String.starts_with ~prefix:"//" location then
    (if String.starts_with ~prefix:"https:" base then "https:" else "http:") ^ location
  else if String.starts_with ~prefix:"/" location then origin ^ location
  else origin ^ directory () ^ location

let is_redirect = function
  | 301 | 302 | 303 | 307 | 308 -> true
  | _ -> false

(* GET [url], following up to [max_redirects] redirects.  Returns the final
   status, response headers, body and the URL that produced them (relative
   links in the body resolve against it).  Raises on network errors, a
   timeout, or a redirect loop; an HTTP error status is returned, not raised. *)
let fetch_url ~env ?(headers = []) ?(timeout = 60.0) url =
  let headers = ("User-Agent", user_agent) :: headers in
  let fetch url =
    let origin, path = url_parts url in
    request ~env ~timeout ~meth:"GET" (parse_url origin) ~path ~headers ~body:"" (fun status headers iter ->
      (status, headers, collect iter))
  in
  let rec go url redirects =
    let status, response_headers, body = fetch url in
    match List.assoc_opt "location" response_headers with
    | Some location when is_redirect status ->
        if redirects >= max_redirects then failwith ("too many redirects: " ^ url)
        else go (resolve_location ~base:url (String.trim location)) (redirects + 1)
    | _ -> (status, response_headers, body, url)
  in
  go url 0

let llm_timeout = 600.0

(* POST JSON to [base_url]'s prefix ^ [path], handing the status and body
   stream to [k]; a non-2xx status raises Http_error. *)
let post_json ~env ~base_url ~path ~headers ~body k =
  let u = parse_url base_url in
  let headers = ("Content-Type", "application/json") :: headers in
  request ~env ~timeout:llm_timeout ~meth:"POST" u ~path:(u.prefix ^ path) ~headers ~body (fun status _ iter ->
    if not (is_success status) then raise (Http_error (status, error_start (collect iter)));
    k iter)

(* POST JSON to [base_url]'s prefix ^ [path]; returns the body.
   Raises Http_error on a non-2xx status. *)
let post ~env ~base_url ~path ~headers ~body =
  post_json ~env ~base_url ~path ~headers ~body collect

(* Like [post], but streams the response body line by line into [on_line]. *)
let post_stream ~env ~base_url ~path ~headers ~body ~on_line =
  post_json ~env ~base_url ~path ~headers ~body (fun iter ->
    let feed, finish = line_splitter ~on_line in
    iter ~on_data:feed;
    finish ())
