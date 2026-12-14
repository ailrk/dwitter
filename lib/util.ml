let to_hex s =
  String.to_seq s
  |> Seq.map (fun c -> Printf.sprintf "%02x" (Char.code c))
  |> List.of_seq
  |> String.concat ""

(* [n] cryptographically random bytes from the kernel, hex-encoded. *)
let random_hex n =
  let read ic =
    match In_channel.really_input_string ic n with
    | Some s -> to_hex s
    | None -> failwith "short read from /dev/urandom"
  in
  In_channel.with_open_bin "/dev/urandom" read

(* PBKDF2-HMAC-SHA256 (RFC 8018), one 32-byte block, as hex. *)
let pbkdf2_sha256 ~password ~salt ~iterations =
  let mac s = Digestif.SHA256.(to_raw_string (hmac_string ~key:password s)) in
  let xor a b = String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code b.[i])) a in
  (* U1 = mac(salt || 1), U_k = mac(U_k-1); the block is U1 xor ... xor Un *)
  let rec rounds k u acc =
    if k > iterations then acc
    else
      let u = mac u in
      rounds (k + 1) u (xor acc u)
  in
  let u1 = mac (salt ^ "\000\000\000\001") in
  to_hex (rounds 2 u1 u1)

let rec mkdir_p dir =
  let is_root = dir = "" || dir = "." || dir = "/" in
  if not is_root && not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with
    | Sys_error _ when Sys.file_exists dir -> ()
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
  let encode c =
    match c with
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' -> String.make 1 c
    | _ -> Printf.sprintf "%%%02X" (Char.code c)
  in
  String.to_seq s
  |> Seq.map encode
  |> List.of_seq
  |> String.concat ""

(* An exception as a message for a person: a Failure's own text, else the
   exception printed. *)
let error_message = function
  | Failure m -> m
  | e -> Printexc.to_string e

(* [s] cut to at most [n] bytes, never inside a UTF-8 sequence. *)
let utf8_prefix s n =
  let is_continuation i = Char.code s.[i] land 0xC0 = 0x80 in
  let rec back i = if i > 0 && is_continuation i then back (i - 1) else i in
  if String.length s <= n then s else String.sub s 0 (back n)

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
  else begin
    let tag = "~" ^ String.sub Digestif.SHA256.(to_hex (digest_string uniq)) 0 12 in
    let room = budget - String.length suffix - String.length tag in
    utf8_prefix stem room ^ tag ^ suffix
  end

(* Delete a file or a directory tree; a missing path is fine.  Returns the
   number of bytes freed. *)
let rec remove_tree path =
  let entries () = try Sys.readdir path with Sys_error _ -> [||] in
  match Unix.lstat path with
  | exception Unix.Unix_error _ ->
      0
  | { Unix.st_kind = Unix.S_DIR; _ } ->
      let freed =
        entries ()
        |> Array.to_list
        |> List.map (fun name -> remove_tree (Filename.concat path name))
        |> List.fold_left ( + ) 0
      in
      (try Unix.rmdir path with Unix.Unix_error _ -> ());
      freed
  | { Unix.st_size; _ } ->
      (try
         Sys.remove path;
         st_size
       with Sys_error _ -> 0)

(* [src] copied to [dst] in blocks, never whole in memory (a file may be
   gigabytes). *)
let copy_file src dst =
  let buf = Bytes.create 65536 in
  In_channel.with_open_bin src (fun ic ->
    Out_channel.with_open_bin dst (fun oc ->
      let rec go () =
        match In_channel.input ic buf 0 (Bytes.length buf) with
        | 0 -> ()
        | n ->
            Out_channel.output oc buf 0 n;
            go ()
      in
      go ()))

(* [dst] made to hold what [src] holds, sub-folders too, each file a hard
   link to its original (a copy when they are on different filesystems), so
   nothing is stored twice.  Files already at [dst] are left alone.
   -> how many files it now holds from [src]. *)
let rec link_tree src dst =
  mkdir_p dst;
  let entries = try Sys.readdir src with Sys_error _ -> [||] in
  let one name =
    let from = Filename.concat src name and target = Filename.concat dst name in
    match Unix.lstat from with
    | { Unix.st_kind = Unix.S_DIR; _ } -> link_tree from target
    | { Unix.st_kind = Unix.S_REG; _ } when Sys.file_exists target -> 1
    | { Unix.st_kind = Unix.S_REG; _ } ->
        (try Unix.link from target with
         | Unix.Unix_error (Unix.EXDEV, _, _) -> copy_file from target);
        1
    | _ -> 0
    | exception Unix.Unix_error _ -> 0
  in
  Array.fold_left (fun n name -> n + one name) 0 entries

(* Does [prefix] start at index [i] of [s]? *)
let starts_at s i prefix =
  let n = String.length prefix in
  i + n <= String.length s && String.sub s i n = prefix

(* Does [s] contain [sub]? *)
let contains s sub =
  let n = String.length s in
  let m = String.length sub in
  let rec from i = i + m <= n && (String.sub s i m = sub || from (i + 1)) in
  m = 0 || from 0

(* [s] cut to at most [n] bytes at a UTF-8 boundary, with "..." when cut. *)
let clip n s = if String.length s <= n then s else utf8_prefix s (n - 3) ^ "..."

(* [s] cut to [max] bytes by dropping its middle, keeping the end:
   "head ...[k chars]... tail". *)
let elide s max =
  let n = String.length s in
  if n <= max then s
  else begin
    let head = utf8_prefix s (max - 30) in
    let tail = String.sub s (n - 27) 27 in
    head ^ Printf.sprintf "\n  ...[%d chars]...\n  " (n - max) ^ tail
  end

(* --- Sizes and terminal text --- *)

let fmt_size bytes =
  let kb = 1_024 in
  let in_units unit = float bytes /. float unit in
  if bytes < kb then Printf.sprintf "%d B" bytes
  else if bytes < kb * kb then Printf.sprintf "%.1f KB" (in_units kb)
  else if bytes < kb * kb * kb then Printf.sprintf "%.1f MB" (in_units (kb * kb))
  else Printf.sprintf "%.2f GB" (in_units (kb * kb * kb))

(* Decode one UTF-8 sequence starting at s.[i]; return (codepoint, byte_length). *)
let utf8_decode s i =
  let n = String.length s in
  let byte k = Char.code s.[i + k] in
  let tail k = byte k land 0x3F in
  let b0 = byte 0 in
  if b0 land 0x80 = 0 then
    (b0, 1)
  else if b0 land 0xE0 = 0xC0 && i + 1 < n then
    (((b0 land 0x1F) lsl 6) lor tail 1, 2)
  else if b0 land 0xF0 = 0xE0 && i + 2 < n then
    (((b0 land 0x0F) lsl 12) lor (tail 1 lsl 6) lor tail 2, 3)
  else if b0 land 0xF8 = 0xF0 && i + 3 < n then
    (((b0 land 0x07) lsl 18) lor (tail 1 lsl 12) lor (tail 2 lsl 6) lor tail 3, 4)
  else
    (b0, 1)

(* The ranges of CJK and other wide codepoints. *)
let wide_ranges =
  [ (0x1100, 0x115F)
  ; (0x2E80, 0x303E)
  ; (0x3040, 0x33FF)
  ; (0x3400, 0x4DBF)
  ; (0x4E00, 0x9FFF)
  ; (0xA000, 0xA4CF)
  ; (0xAC00, 0xD7AF)
  ; (0xF900, 0xFAFF)
  ; (0xFE10, 0xFE6F)
  ; (0xFF00, 0xFF60)
  ; (0xFFE0, 0xFFE6)
  ; (0x20000, 0x2CEAF)
  ]

(* Terminal display width of a Unicode codepoint: 2 for CJK/wide, 1 otherwise. *)
let codepoint_width cp =
  let within (lo, hi) = cp >= lo && cp <= hi in
  if List.exists within wide_ranges then 2 else 1

(* The codepoints of [s]: (byte offset, codepoint, byte length). *)
let codepoints s =
  let n = String.length s in
  let rec from i () =
    if i >= n then Seq.Nil
    else
      let cp, len = utf8_decode s i in
      Seq.Cons ((i, cp, len), from (i + len))
  in
  from 0

let display_width s =
  codepoints s
  |> Seq.fold_left (fun w (_, cp, _) -> w + codepoint_width cp) 0

(* Truncate s so its display width is at most max_w, appending suffix if cut. *)
let truncate_display s max_w suffix =
  let target = max_w - display_width suffix in
  (* the bytes of the longest prefix within [target] columns *)
  let rec cut_at width = function
    | Seq.Nil -> String.length s
    | Seq.Cons ((i, cp, _), rest) ->
        let width = width + codepoint_width cp in
        if width > target then i else cut_at width (rest ())
  in
  if display_width s <= max_w then s
  else String.sub s 0 (cut_at 0 (codepoints s ())) ^ suffix

(* "2026-12-12T10:23:34Z": a time as UTC, to the second *)
let iso8601 t =
  let g = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (g.tm_year + 1900) (g.tm_mon + 1) g.tm_mday g.tm_hour g.tm_min g.tm_sec
