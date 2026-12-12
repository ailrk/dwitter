let to_hex s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

(* [n] cryptographically random bytes from the kernel, hex-encoded. *)
let random_hex n =
  In_channel.with_open_bin "/dev/urandom" (fun ic ->
    match In_channel.really_input_string ic n with
    | Some s -> to_hex s
    | None -> failwith "short read from /dev/urandom")

(* PBKDF2-HMAC-SHA256 (RFC 8018), one 32-byte block, as hex. *)
let pbkdf2_sha256 ~password ~salt ~iterations =
  let mac s = Digestif.SHA256.(to_raw_string (hmac_string ~key:password s)) in
  let acc = Bytes.of_string (mac (salt ^ "\000\000\000\001")) in
  let u   = ref (Bytes.to_string acc) in
  for _ = 2 to iterations do
    u := mac !u;
    Bytes.iteri (fun i c -> Bytes.set acc i (Char.chr (Char.code c lxor Char.code !u.[i]))) acc
  done;
  to_hex (Bytes.to_string acc)

let rec mkdir_p dir =
  if dir <> "" && dir <> "." && dir <> "/" && not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir -> ()
  end

let with_mutex m f =
  Eio.Mutex.lock m;
  Fun.protect ~finally:(fun () -> Eio.Mutex.unlock m) f

(* Run [f], returning [default] on any error — except Eio cancellation, which
   must always propagate or the fiber can't be stopped. *)
let ignore_errors ~default f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | _ -> default

(* Percent-encoding: everything but RFC 3986's unreserved characters (as
   SigV4 signing requires, and safe in any query value). *)
let url_encode s =
  let buf = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | 'A'..'Z' | 'a'..'z' | '0'..'9' | '-' | '_' | '.' | '~' -> Buffer.add_char buf c
    | _ -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))) s;
  Buffer.contents buf

(* An exception as a message for a person: a Failure's own text, else the
   exception printed. *)
let error_message = function
  | Failure m -> m
  | e -> Printexc.to_string e

(* [s] cut to at most [n] bytes, never inside a UTF-8 sequence. *)
let utf8_prefix s n =
  if String.length s <= n then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back n)

(* Filesystems cap one file name at 255 bytes (NAME_MAX). *)
let name_max = 255

(* A file name [stem ^ suffix] that fits in NAME_MAX with [reserve] bytes to
   spare (e.g. for a ".part" suffix added later).  When too long, [stem] is
   cut at a UTF-8 boundary and "~" plus a hash of [uniq] is appended, so
   names that only differ past the cut stay distinct.  [suffix] (extension,
   version tag) is always kept whole. *)
let fit_file_name ?(reserve = 0) ~uniq ~stem suffix =
  let budget = name_max - reserve in
  if String.length stem + String.length suffix <= budget then stem ^ suffix
  else
    let tag = "~" ^ String.sub Digestif.SHA256.(to_hex (digest_string uniq)) 0 12 in
    utf8_prefix stem (budget - String.length suffix - String.length tag) ^ tag ^ suffix

(* Delete a file or a directory tree; a missing path is fine.  Returns the
   number of bytes freed. *)
let rec remove_tree path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> 0
  | { Unix.st_kind = Unix.S_DIR; _ } ->
    let freed = Array.fold_left (fun n f -> n + remove_tree (Filename.concat path f)) 0
        (try Sys.readdir path with Sys_error _ -> [||]) in
    (try Unix.rmdir path with Unix.Unix_error _ -> ());
    freed
  | { Unix.st_size; _ } -> (try Sys.remove path; st_size with Sys_error _ -> 0)

(* Does [s] contain [sub]? *)
let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  m = 0 || go 0

(* [s] cut to at most [n] bytes at a UTF-8 boundary, with "..." when cut. *)
let clip n s = if String.length s <= n then s else utf8_prefix s (n - 3) ^ "..."

(* [s] cut to [max] bytes by dropping its middle, keeping the end:
   "head ...[k chars]... tail". *)
let elide s max =
  let n = String.length s in
  if n <= max then s
  else utf8_prefix s (max - 30)
       ^ Printf.sprintf "\n  ...[%d chars]...\n  " (n - max)
       ^ String.sub s (n - 27) 27

(* --- Sizes and terminal text --- *)

let fmt_size bytes =
  if      bytes < 1_024         then Printf.sprintf "%d B"    bytes
  else if bytes < 1_024 * 1_024 then Printf.sprintf "%.1f KB" (float bytes /. 1_024.)
  else if bytes < 1_024 * 1_024 * 1_024 then Printf.sprintf "%.1f MB" (float bytes /. 1_024. /. 1_024.)
  else                               Printf.sprintf "%.2f GB" (float bytes /. 1_024. /. 1_024. /. 1_024.)

(* Decode one UTF-8 sequence starting at s.[i]; return (codepoint, byte_length). *)
let utf8_decode s i =
  let n = String.length s in
  let b0 = Char.code s.[i] in
  if b0 land 0x80 = 0 then (b0, 1)
  else if b0 land 0xE0 = 0xC0 && i + 1 < n then
    let b1 = Char.code s.[i+1] in
    ((b0 land 0x1F) lsl 6 lor (b1 land 0x3F), 2)
  else if b0 land 0xF0 = 0xE0 && i + 2 < n then
    let b1 = Char.code s.[i+1] in
    let b2 = Char.code s.[i+2] in
    ((b0 land 0x0F) lsl 12 lor (b1 land 0x3F) lsl 6 lor (b2 land 0x3F), 3)
  else if b0 land 0xF8 = 0xF0 && i + 3 < n then
    let b1 = Char.code s.[i+1] in
    let b2 = Char.code s.[i+2] in
    let b3 = Char.code s.[i+3] in
    ((b0 land 0x07) lsl 18 lor (b1 land 0x3F) lsl 12
     lor (b2 land 0x3F) lsl 6 lor (b3 land 0x3F), 4)
  else (b0, 1)

(* Terminal display width of a Unicode codepoint: 2 for CJK/wide, 1 otherwise. *)
let codepoint_width cp =
  if (cp >= 0x1100 && cp <= 0x115F)
  || (cp >= 0x2E80 && cp <= 0x303E)
  || (cp >= 0x3040 && cp <= 0x33FF)
  || (cp >= 0x3400 && cp <= 0x4DBF)
  || (cp >= 0x4E00 && cp <= 0x9FFF)
  || (cp >= 0xA000 && cp <= 0xA4CF)
  || (cp >= 0xAC00 && cp <= 0xD7AF)
  || (cp >= 0xF900 && cp <= 0xFAFF)
  || (cp >= 0xFE10 && cp <= 0xFE6F)
  || (cp >= 0xFF00 && cp <= 0xFF60)
  || (cp >= 0xFFE0 && cp <= 0xFFE6)
  || (cp >= 0x20000 && cp <= 0x2CEAF)
  then 2 else 1

let display_width s =
  let n = String.length s in
  let w = ref 0 in
  let i = ref 0 in
  while !i < n do
    let (cp, bytes) = utf8_decode s !i in
    w := !w + codepoint_width cp;
    i := !i + bytes
  done;
  !w

(* Truncate s so its display width is at most max_w, appending suffix if cut. *)
let truncate_display s max_w suffix =
  if display_width s <= max_w then s
  else begin
    let suf_w  = display_width suffix in
    let target = max_w - suf_w in
    let n      = String.length s in
    let w      = ref 0 in
    let i      = ref 0 in
    let cut    = ref 0 in
    while !i < n && !w < target do
      let (cp, bytes) = utf8_decode s !i in
      let cw = codepoint_width cp in
      if !w + cw > target then i := n  (* stop *)
      else begin w := !w + cw; i := !i + bytes; cut := !i end
    done;
    String.sub s 0 !cut ^ suffix
  end


(* "2026-12-12T10:23:34Z": a time as UTC, to the second *)
let iso8601 t =
  let g = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (g.tm_year + 1900) (g.tm_mon + 1) g.tm_mday g.tm_hour g.tm_min g.tm_sec
