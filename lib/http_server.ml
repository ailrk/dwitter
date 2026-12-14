(* Minimal HTTP/1.1 server over raw eio TCP.
   Parses method + path + headers and hands off to a handler, which reads
   the body as it needs it: whole, or streamed.
   The handler receives the raw flow for SSE connections that need
   to stay open and stream. *)

let url_decode s =
  let n = String.length s in
  let out = Buffer.create n in
  let byte_of_hex i =
    match int_of_string_opt ("0x" ^ String.sub s (i + 1) 2) with
    | Some code -> Buffer.add_char out (Char.chr code)
    | None -> Buffer.add_char out '%'
  in
  let rec go i =
    if i < n then
      match s.[i] with
      | '+' ->
          Buffer.add_char out ' ';
          go (i + 1)
      | '%' when i + 2 < n ->
          byte_of_hex i;
          go (i + 3)
      | c ->
          Buffer.add_char out c;
          go (i + 1)
  in
  go 0;
  Buffer.contents out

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

let reason_phrase = function
  | 200 -> "OK"
  | 201 -> "Created"
  | 204 -> "No Content"
  | 302 -> "Found"
  | 400 -> "Bad Request"
  | 401 -> "Unauthorized"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | 500 -> "Internal Server Error"
  | _ -> "Unknown"

let write_response ?(headers = []) flow status body =
  (* the first answer is the one [answered] reports *)
  (match Eio.Fiber.get answer_key with
   | Some answer when !answer = None -> answer := Some (status, body)
   | _ -> ());
  let all_headers =
    [ ("Content-Length", string_of_int (String.length body))
    ; ("Connection", "close")
    ]
    @ headers
  in
  let header_lines =
    all_headers
    |> List.map (fun (k, v) -> k ^ ": " ^ v)
    |> String.concat "\r\n"
  in
  let response = Printf.sprintf "HTTP/1.1 %d %s\r\n%s\r\n\r\n%s" status (reason_phrase status) header_lines body in
  Eio.Buf_write.with_flow flow (fun bw -> Eio.Buf_write.string bw response)

(* A file as the answer, read from disk as it is sent: a document may be
   gigabytes, never held whole in memory.  [answered] reports it as (200,
   ""). *)
let write_file ?(headers = []) flow path =
  (match Eio.Fiber.get answer_key with
   | Some answer when !answer = None -> answer := Some (200, "")
   | _ -> ());
  Eio.Path.with_open_in path (fun src ->
    let size = Optint.Int63.to_string (Eio.File.stat src).size in
    let all_headers = [ ("Content-Length", size); ("Connection", "close") ] @ headers in
    let head =
      all_headers
      |> List.map (fun (k, v) -> k ^ ": " ^ v)
      |> String.concat "\r\n"
    in
    Eio.Flow.copy_string (Printf.sprintf "HTTP/1.1 200 OK\r\n%s\r\n\r\n" head) flow;
    Eio.Flow.copy src flow)

let write_json flow status json =
  write_response flow status json ~headers:[ ("Content-Type", "application/json") ]

let write_redirect flow location =
  write_response flow 302 "" ~headers:[ ("Location", location) ]

(* "/path?a=1&b" -> ("/path", [("a", "1"); ("b", "")]) *)
let split_target target =
  let pair p =
    match String.split_on_char '=' p with
    | [ k; v ] -> Some (url_decode k, url_decode v)
    | [ k ] -> Some (url_decode k, "")
    | _ -> None
  in
  match String.split_on_char '?' target with
  | [] -> (target, [])
  | [ path ] -> (path, [])
  | path :: rest ->
      let query =
        String.concat "?" rest
        |> String.split_on_char '&'
        |> List.filter_map pair
      in
      (path, query)

(* Header lines up to the blank line; names lowercased (they are
   case-insensitive). *)
let read_headers reader =
  let rec go headers =
    let line = String.trim (Eio.Buf_read.line reader) in
    if line = "" then List.rev headers
    else
      match String.split_on_char ':' line with
      | name :: rest ->
          let value = String.trim (String.concat ":" rest) in
          go ((String.lowercase_ascii (String.trim name), value) :: headers)
      | [] -> go headers
  in
  go []

let content_length headers =
  match List.assoc_opt "content-length" headers with
  | None -> 0
  | Some n ->
      (match int_of_string_opt (String.trim n) with
       | Some n when n >= 0 -> n
       | _ -> failwith "bad Content-Length")

(* Parse request line + headers from an incoming connection. *)
let parse_head reader =
  let parts = String.split_on_char ' ' (String.trim (Eio.Buf_read.line reader)) in
  let part i default = Option.value ~default (List.nth_opt parts i) in
  let meth = part 0 "GET" in
  let path, query = split_target (part 1 "/") in
  let headers = read_headers reader in
  (meth, path, query, headers, content_length headers)

(* A client gets this long to send its request's head, and its body when
   read whole; a streamed body gets this long for each chunk.  Idle or
   trickling connections are dropped.  Responses — including long-lived SSE
   streams — are not limited. *)
let request_timeout = 30.0

let max_body = 8 * 1024 * 1024   (* read whole *)
let chunk_size = 65536

let read_request ~clock flow =
  let reader = Eio.Buf_read.of_flow flow ~max_size:max_body in
  let timed f = Eio.Time.with_timeout_exn clock request_timeout f in
  let meth, path, query, headers, body_length = timed (fun () -> parse_head reader) in
  let next_chunk left () =
    Eio.Buf_read.ensure reader 1;
    let available = Eio.Buf_read.buffered_bytes reader in
    Eio.Buf_read.take (min left (min chunk_size available)) reader
  in
  let read_body f =
    let rec go left =
      if left > 0 then begin
        let chunk = timed (next_chunk left) in
        f chunk;
        go (left - String.length chunk)
      end
    in
    go body_length
  in
  let whole =
    lazy
      (if body_length > max_body then failwith "request body too large";
       timed (fun () -> Eio.Buf_read.take body_length reader))
  in
  { meth; path; query; headers; body_length; read_body; body = (fun () -> Lazy.force whole) }

let handle_connection ~clock handler flow =
  match read_request ~clock flow with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _ -> ()   (* a bad request: just close *)
  | req ->
      (try handler flow req with
       | Eio.Cancel.Cancelled _ as e -> raise e
       | _ -> ())       (* a dropped connection (an SSE client went away...): just close *)

(* accept_fork runs each connection in its own fiber and closes its socket
   when the handler returns or raises. *)
let run ~env ~sw ~port handler =
  let clock = Eio.Stdenv.clock env in
  let address = `Tcp (Eio.Net.Ipaddr.V4.any, port) in
  let socket = Eio.Net.listen (Eio.Stdenv.net env) ~sw ~reuse_addr:true ~backlog:128 address in
  let serve flow _address = handle_connection ~clock handler flow in
  let rec accept_loop () =
    Eio.Net.accept_fork ~sw socket ~on_error:ignore serve;
    accept_loop ()
  in
  accept_loop ()
