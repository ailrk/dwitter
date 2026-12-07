(* Minimal HTTP client over raw eio TCP.
   Only supports POST with a string body to http://host:port paths.
   No HTTPS, no redirects. *)

let parse_base_url url =
  let https, without_scheme =
    if String.length url >= 8 && String.sub url 0 8 = "https://"
    then true,  String.sub url 8 (String.length url - 8)
    else if String.length url >= 7 && String.sub url 0 7 = "http://"
    then false, String.sub url 7 (String.length url - 7)
    else false, url
  in
  let default_port = if https then 443 else 80 in
  (* ignore any path component, e.g. "host:11434/" *)
  let authority = match String.index_opt without_scheme '/' with
    | Some i -> String.sub without_scheme 0 i
    | None   -> without_scheme
  in
  match String.split_on_char ':' authority with
  | [host; port_s] ->
    (match int_of_string_opt port_s with
     | Some p -> host, p
     | None   -> failwith ("Malformed port in URL: " ^ url))
  | [host]         -> host, default_port
  | _              -> failwith ("Malformed URL: " ^ url)

let is_https url =
  String.length url >= 8 && String.sub url 0 8 = "https://"

exception Http_error of int * string

let () = Printexc.register_printer (function
  | Http_error (code, body) -> Some (Printf.sprintf "HTTP %d: %s" code body)
  | _ -> None)

(* Read the status line, return the status code (0 if unparseable). *)
let read_status reader =
  match String.split_on_char ' ' (Eio.Buf_read.line reader) with
  | _ :: code :: _ -> (try int_of_string (String.trim code) with _ -> 0)
  | _ -> 0

(* On a non-2xx status, drain (a bounded prefix of) the body and raise. *)
let check_status reader status =
  if status < 200 || status >= 300 then begin
    let body = try Eio.Buf_read.take_all reader with _ -> "" in
    let body = String.trim body in
    let body = if String.length body > 300 then String.sub body 0 300 else body in
    raise (Http_error (status, body))
  end

(* Read headers (after the status line), return true if Transfer-Encoding: chunked *)
let parse_headers reader =
  let chunked = ref false in
  let rec loop () =
    let line = String.trim (Eio.Buf_read.line reader) in
    if line = "" then ()
    else begin
      (let lc = String.lowercase_ascii line in
       let n = String.length lc in
       if n > 18 && String.sub lc 0 18 = "transfer-encoding:" then
         let v = String.trim (String.sub lc 18 (n - 18)) in
         if v = "chunked" then chunked := true);
      loop ()
    end
  in
  loop ();
  !chunked

(* Decode one chunked TE chunk.  Returns None on the terminal zero-size chunk. *)
let read_one_chunk reader =
  let size_line = String.trim (Eio.Buf_read.line reader) in
  let hex = match String.split_on_char ';' size_line with
    | h :: _ -> String.trim h | [] -> size_line
  in
  let size = try int_of_string ("0x" ^ hex) with _ -> 0 in
  if size = 0 then None
  else begin
    let data = Eio.Buf_read.take size reader in
    ignore (Eio.Buf_read.line reader);  (* trailing CRLF *)
    Some data
  end

(* Decode a chunked body and call on_line for each complete NDJSON line. *)
let read_chunked_lines reader ~on_line =
  let pending = Buffer.create 512 in
  let flush_lines () =
    let s     = Buffer.contents pending in
    let parts = String.split_on_char '\n' s in
    match List.rev parts with
    | [] -> ()
    | last :: rev_rest ->
      Buffer.clear pending;
      Buffer.add_string pending last;
      List.rev rev_rest |> List.iter (fun l ->
        let l = String.trim l in if l <> "" then on_line l)
  in
  (try
    while true do
      match read_one_chunk reader with
      | None       -> raise Exit
      | Some chunk ->
        Buffer.add_string pending chunk;
        flush_lines ()
    done
  with Exit | End_of_file | Failure _ -> ());
  let rem = String.trim (Buffer.contents pending) in
  if rem <> "" then on_line rem

(* Resolve a hostname to a TCP addr (IPv4 only) and connect. *)
let resolve_and_connect ~sw net host port =
  let infos =
    Eio_unix.run_in_systhread (fun () ->
      Unix.getaddrinfo host "" [Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
                                Unix.AI_FAMILY   Unix.PF_INET]) in
  let last_err = ref None in
  let rec try_next = function
    | [] ->
      (match !last_err with
       | Some e -> raise e
       | None   -> failwith ("Cannot resolve host: " ^ host))
    | {Unix.ai_addr = Unix.ADDR_INET (addr, _); _} :: rest ->
      let s = Unix.string_of_inet_addr addr in
      (match String.split_on_char '.' s with
      | [a; b; c; d] ->
        let raw = Bytes.create 4 in
        List.iteri (fun i n -> Bytes.set raw i (Char.chr (int_of_string n)))
          [a; b; c; d];
        (try Eio.Net.connect ~sw net
               (`Tcp (Eio.Net.Ipaddr.of_raw (Bytes.to_string raw), port))
         with
         | Eio.Cancel.Cancelled _ as e -> raise e
         | e -> last_err := Some e; try_next rest)
      | _ -> try_next rest)
    | _ :: rest -> try_next rest
  in
  try_next infos

(* Send a raw HTTP request string over a plain TCP flow, return (status, body). *)
let http_get_flow flow path host headers =
  let hdr_str = List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers
                |> String.concat "" in
  let req = Printf.sprintf
    "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n%s\r\n"
    path host hdr_str in
  Eio.Buf_write.with_flow flow (fun bw -> Eio.Buf_write.string bw req);
  let reader = Eio.Buf_read.of_flow flow ~max_size:(128 * 1024 * 1024) in
  let status  = read_status reader in
  let chunked = parse_headers reader in
  let body =
    if chunked then begin
      let buf = Buffer.create 65536 in
      (try while true do
        match read_one_chunk reader with
        | None   -> raise Exit
        | Some s -> Buffer.add_string buf s
       done with Exit | End_of_file -> ());
      Buffer.contents buf
    end else
      Eio.Buf_read.take_all reader
  in
  (status, body)

(* HTTPS GET via ssl in a systhread (blocking I/O). *)
let get_https ~host ~port ~path ~headers =
  Eio_unix.run_in_systhread (fun () ->
    Ssl.init ();
    let ctx = Ssl.create_context Ssl.TLSv1_2 Ssl.Client_context in
    Ssl.set_verify ctx [Ssl.Verify_peer] None;
    ignore (Ssl.set_default_verify_paths ctx);
    let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    let infos = Unix.getaddrinfo host "" [Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
                                          Unix.AI_FAMILY   Unix.PF_INET] in
    let addr = match infos with
      | {Unix.ai_addr = Unix.ADDR_INET (a, _); _} :: _ -> Unix.ADDR_INET (a, port)
      | _ -> failwith ("Cannot resolve host: " ^ host)
    in
    Unix.connect sock addr;
    let ssl_sock = Ssl.embed_socket sock ctx in
    Ssl.set_client_SNI_hostname ssl_sock host;
    Ssl.connect ssl_sock;
    let hdr_str = List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers
                  |> String.concat "" in
    let req = Printf.sprintf
      "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n%s\r\n"
      path host hdr_str in
    let req_bytes = Bytes.of_string req in
    ignore (Ssl.write ssl_sock req_bytes 0 (Bytes.length req_bytes));
    let buf = Buffer.create 65536 in
    let tmp = Bytes.create 8192 in
    (try while true do
      let n = Ssl.read ssl_sock tmp 0 (Bytes.length tmp) in
      if n = 0 then raise Exit
      else Buffer.add_subbytes buf tmp 0 n
    done with Exit | End_of_file | Ssl.Read_error _ -> ());
    (try Ssl.shutdown ssl_sock with _ -> ());
    Unix.close sock;
    let raw = Buffer.contents buf in
    let crlf2 = "\r\n\r\n" in
    let header_end =
      let rec find i =
        if i + 4 > String.length raw then String.length raw
        else if String.sub raw i 4 = crlf2 then i
        else find (i + 1)
      in find 0
    in
    let header_part = String.sub raw 0 header_end in
    let body_start  = min (header_end + 4) (String.length raw) in
    let body        = String.sub raw body_start (String.length raw - body_start) in
    let status = match String.split_on_char '\n' header_part with
      | first :: _ ->
        (match String.split_on_char ' ' (String.trim first) with
         | _ :: code :: _ -> (try int_of_string (String.trim code) with _ -> 0)
         | _ -> 0)
      | _ -> 0
    in
    (status, body))

(* GET any HTTP/HTTPS host. Returns (status_code, body).
   Uses an internal switch so callers don't need to manage one. *)
let get ~env ~base_url ~path ~headers =
  let host, port = parse_base_url base_url in
  if is_https base_url then
    get_https ~host ~port ~path ~headers
  else begin
    let net = Eio.Stdenv.net env in
    Eio.Switch.run (fun sw ->
      let flow = resolve_and_connect ~sw net host port in
      http_get_flow flow path host headers)
  end

(* Resolve [base_url]'s host and connect.  POSTs are plain HTTP only. *)
let connect_base ~sw ~env base_url =
  if is_https base_url then
    failwith ("https is not supported for LLM backends: " ^ base_url);
  let host, port = parse_base_url base_url in
  host, port, resolve_and_connect ~sw (Eio.Stdenv.net env) host port

(* Non-streaming: HTTP/1.0 request, read full body, 600s timeout.
   The connection lives in its own switch so the socket is closed on return. *)
let post ~env ~base_url ~path ~body =
  Eio.Switch.run @@ fun sw ->
  let timeout_s = 600.0 in
  let clock = Eio.Stdenv.clock env in
  let host, port, flow = connect_base ~sw ~env base_url in
  let request = Printf.sprintf
    "POST %s HTTP/1.0\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s"
    path host port (String.length body) body
  in
  Eio.Buf_write.with_flow flow (fun bw -> Eio.Buf_write.string bw request);
  let reader = Eio.Buf_read.of_flow flow ~max_size:(16 * 1024 * 1024) in
  match Eio.Fiber.first
    (fun () ->
      let status = read_status reader in
      ignore (parse_headers reader);
      check_status reader status;
      try Some (Eio.Buf_read.take_all reader)
      with End_of_file -> Some "")
    (fun () -> Eio.Time.sleep clock timeout_s; None)
  with
  | Some body -> body
  | None      -> failwith (Printf.sprintf "Ollama timeout after %.0fs" timeout_s)

(* Streaming: HTTP/1.1 request with chunked TE decoding, 600s timeout.
   Calls on_line for each complete NDJSON line as it arrives. *)
let post_stream ~env ~base_url ~path ~body ~on_line =
  Eio.Switch.run @@ fun sw ->
  let timeout_s = 600.0 in
  let clock = Eio.Stdenv.clock env in
  let host, port, flow = connect_base ~sw ~env base_url in
  let request = Printf.sprintf
    "POST %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
    path host port (String.length body) body
  in
  Eio.Buf_write.with_flow flow (fun bw -> Eio.Buf_write.string bw request);
  let reader = Eio.Buf_read.of_flow flow ~max_size:(16 * 1024 * 1024) in
  let read () =
    let status  = read_status reader in
    let chunked = parse_headers reader in
    if status < 200 || status >= 300 then begin
      (* error bodies may be chunked too; collect them before raising *)
      let buf = Buffer.create 256 in
      if chunked then read_chunked_lines reader ~on_line:(Buffer.add_string buf)
      else (try Buffer.add_string buf (Eio.Buf_read.take_all reader) with _ -> ());
      let body = Buffer.contents buf in
      raise (Http_error (status,
        if String.length body > 300 then String.sub body 0 300 else body))
    end;
    try
      if chunked
      then read_chunked_lines reader ~on_line
      else
        (try while true do
          let line = String.trim (Eio.Buf_read.line reader) in
          if line <> "" then on_line line
         done with End_of_file -> ())
    with End_of_file -> ()
  in
  match Eio.Fiber.first
    (fun () -> read (); true)
    (fun () -> Eio.Time.sleep clock timeout_s; false)
  with
  | true  -> ()
  | false -> failwith (Printf.sprintf "Ollama timeout after %.0fs" timeout_s)
