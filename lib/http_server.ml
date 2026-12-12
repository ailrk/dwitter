(* Minimal HTTP/1.1 server over raw eio TCP.
   Parses method + path + headers and hands off to a handler, which reads
   the body as it needs it: whole, or streamed.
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

(* The body is left on the connection until the handler asks for it: all
   at once with [body ()] (bounded in size and time, like the head), or
   streamed with [read_body] (an upload: any size, each chunk within the
   request timeout). *)
type request = {
  meth        : string;
  path        : string;
  query       : (string * string) list;
  headers     : (string * string) list;
  body_length : int;                         (* Content-Length; 0 if none *)
  body        : unit -> string;
  read_body   : (string -> unit) -> unit;   (* each chunk, in order *)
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

(* What a request was answered with (status, body), for whoever runs its
   handler under [answered]: fiber-local, so each request sees its own. *)
let answer_key : (int * string) option ref Eio.Fiber.key = Eio.Fiber.create_key ()

let answered f =
  let answer = ref None in
  Eio.Fiber.with_binding answer_key answer f;
  !answer

let write_response ?(headers = []) flow status body =
  Option.iter (fun a -> if !a = None then a := Some (status, body)) (Eio.Fiber.get answer_key);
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
  meth, path, query, headers, body_length

(* A client gets this long to send its request's head, and its body when
   read whole; a streamed body gets this long for each chunk.  Idle or
   trickling connections are dropped.  Responses — including long-lived SSE
   streams — are not limited. *)
let request_timeout = 30.0

let max_body = 8 * 1024 * 1024   (* read whole *)
let chunk_size = 65536

let handle_connection ~clock handler flow =
  match
    let reader = Eio.Buf_read.of_flow flow ~max_size:max_body in
    let meth, path, query, headers, body_length =
      Eio.Time.with_timeout_exn clock request_timeout (fun () -> parse_head reader) in
    let timed f = Eio.Time.with_timeout_exn clock request_timeout f in
    let read_body f =
      let rec go left =
        if left > 0 then begin
          let chunk = timed (fun () ->
            Eio.Buf_read.ensure reader 1;
            Eio.Buf_read.take (min left (min chunk_size (Eio.Buf_read.buffered_bytes reader))) reader) in
          f chunk;
          go (left - String.length chunk)
        end in
      go body_length in
    let whole = lazy (
      if body_length > max_body then failwith "request body too large";
      timed (fun () -> Eio.Buf_read.take body_length reader)) in
    { meth; path; query; headers; body_length; read_body; body = (fun () -> Lazy.force whole) }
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
let run ~env ~sw ~port handler =
  let net    = Eio.Stdenv.net env in
  let socket = Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:128
    (`Tcp (Eio.Net.Ipaddr.V4.any, port))
  in
  let rec accept_loop () =
    Eio.Net.accept_fork ~sw socket ~on_error:ignore
      (fun flow _addr -> handle_connection ~clock:(Eio.Stdenv.clock env) handler flow);
    accept_loop ()
  in
  accept_loop ()
