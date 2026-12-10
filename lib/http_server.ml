(* Minimal HTTP/1.1 server over raw eio TCP.
   Parses method + path, reads body, hands off to a handler.
   The handler receives the raw flow for SSE connections that need
   to stay open and stream. *)

let url_decode s =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    (match s.[!i] with
    | '+' -> Buffer.add_char buf ' '; incr i
    | '%' when !i + 2 < n ->
      let hex = String.sub s (!i + 1) 2 in
      (try Buffer.add_char buf (Char.chr (int_of_string ("0x" ^ hex)))
       with _ -> Buffer.add_char buf '%');
      i := !i + 3
    | c -> Buffer.add_char buf c; incr i)
  done;
  Buffer.contents buf

(* A request's body is read before the handler runs ([body]) — except on
   the routes [run]'s [streamed] picks (uploads), where [body] is "" and the
   handler pulls it with [read_body], chunk by chunk, never all in memory. *)
type request = {
  meth        : string;
  path        : string;
  query       : (string * string) list;
  headers     : (string * string) list;
  body        : string;
  body_length : int;                            (* Content-Length; 0 if none *)
  read_body   : (string -> unit) -> unit;      (* each chunk, in order *)
}

let content_type path =
  match Filename.extension path with
  | ".html"  -> "text/html; charset=utf-8"
  | ".js"    -> "application/javascript"
  | ".mjs"   -> "application/javascript"
  | ".css"   -> "text/css"
  | ".json"  -> "application/json"
  | ".woff"  -> "font/woff"
  | ".woff2" -> "font/woff2"
  | ".ttf"   -> "font/ttf"
  | ".svg"   -> "image/svg+xml"
  | _        -> "application/octet-stream"

let write_response ?(headers = []) flow status body =
  let reason = match status with
    | 200 -> "OK" | 201 -> "Created" | 204 -> "No Content"
    | 302 -> "Found"
    | 400 -> "Bad Request" | 401 -> "Unauthorized" | 404 -> "Not Found"
    | 405 -> "Method Not Allowed"
    | 500 -> "Internal Server Error" | _ -> "Unknown"
  in
  let base_headers =
    [ "Content-Length", string_of_int (String.length body)
    ; "Connection", "close"
    ]
  in
  let all_headers = base_headers @ headers in
  let header_str =
    List.map (fun (k, v) -> k ^ ": " ^ v) all_headers
    |> String.concat "\r\n"
  in
  let response = Printf.sprintf "HTTP/1.1 %d %s\r\n%s\r\n\r\n%s"
    status reason header_str body
  in
  Eio.Buf_write.with_flow flow (fun bw ->
    Eio.Buf_write.string bw response
  )

let write_json flow status json =
  write_response flow status json
    ~headers:["Content-Type", "application/json"]

let write_redirect flow location =
  write_response flow 302 "" ~headers:["Location", location]

(* Parse request line + headers from an incoming connection. *)
let parse_head reader =
  let request_line = Eio.Buf_read.line reader in
  let parts = String.split_on_char ' ' (String.trim request_line) in
  let meth     = List.nth_opt parts 0 |> Option.value ~default:"GET" in
  let raw_path = List.nth_opt parts 1 |> Option.value ~default:"/" in
  let path, query =
    match String.split_on_char '?' raw_path with
    | [p]      -> p, []
    | p :: qs  ->
      let pairs = String.split_on_char '&' (String.concat "?" qs) in
      let parsed = List.filter_map (fun pair ->
        match String.split_on_char '=' pair with
        | [k; v] -> Some (url_decode k, url_decode v)
        | [k]    -> Some (url_decode k, "")
        | _      -> None) pairs
      in
      p, parsed
    | [] -> raw_path, []
  in
  let rec read_headers acc =
    let line = String.trim (Eio.Buf_read.line reader) in
    if line = "" then List.rev acc
    else match String.split_on_char ':' line with
      | k :: rest ->
        (* header names are case-insensitive: store them lowercased *)
        let v = String.trim (String.concat ":" rest) in
        read_headers ((String.lowercase_ascii (String.trim k), v) :: acc)
      | [] -> read_headers acc
  in
  let headers = read_headers [] in
  let body_length = match List.assoc_opt "content-length" headers with
    | Some n -> (match int_of_string_opt (String.trim n) with
        | Some n when n >= 0 -> n
        | _ -> failwith "bad Content-Length")
    | None -> 0 in
  { meth; path; query; headers; body = ""; body_length; read_body = (fun _ -> ()) }

(* A client gets this long to send its whole request (line, headers, body);
   idle or trickling connections are dropped.  A streamed body instead gets
   this long for each chunk.  Responses — including long-lived SSE streams —
   are not limited. *)
let request_timeout = 30.0

let chunk_size = 65536

let handle_connection ~clock ~streamed handler flow =
  match
    let reader = Eio.Buf_read.of_flow flow ~max_size:(8 * 1024 * 1024) in
    Eio.Time.with_timeout_exn clock request_timeout (fun () ->
      let req = parse_head reader in
      if streamed req.meth req.path then
        let read_body f =
          let rec go left =
            if left > 0 then begin
              let chunk = Eio.Time.with_timeout_exn clock request_timeout (fun () ->
                Eio.Buf_read.ensure reader 1;
                Eio.Buf_read.take (min left (min chunk_size (Eio.Buf_read.buffered_bytes reader))) reader) in
              f chunk;
              go (left - String.length chunk)
            end in
          go req.body_length in
        { req with read_body }
      else
        let body = Eio.Buf_read.take req.body_length reader in
        { req with body; read_body = (fun f -> if body <> "" then f body) })
  with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _  -> ()   (* bad request — just close *)
  | req ->
    (try handler flow req
     with
     | Eio.Cancel.Cancelled _ as e -> raise e
     | _ -> ())          (* connection drop (SSE disconnect, etc.) — just close *)

(* accept_fork runs each connection in its own fiber and closes its socket
   when the handler returns or raises. *)
let run ?(streamed = fun _ _ -> false) ~env ~sw ~port handler =
  let net    = Eio.Stdenv.net env in
  let socket = Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:128
    (`Tcp (Eio.Net.Ipaddr.V4.any, port))
  in
  let rec accept_loop () =
    Eio.Net.accept_fork ~sw socket ~on_error:ignore
      (fun flow _addr -> handle_connection ~clock:(Eio.Stdenv.clock env) ~streamed handler flow);
    accept_loop ()
  in
  accept_loop ()
