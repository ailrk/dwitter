(* [n] cryptographically random bytes from the kernel, hex-encoded. *)
let random_hex n =
  In_channel.with_open_bin "/dev/urandom" (fun ic ->
    match In_channel.really_input_string ic n with
    | Some s -> String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c))
                                    (List.of_seq (String.to_seq s)))
    | None -> failwith "short read from /dev/urandom")

let with_mutex m f =
  Eio.Mutex.lock m;
  Fun.protect ~finally:(fun () -> Eio.Mutex.unlock m) f

(* Run [f], returning [default] on any error — except Eio cancellation, which
   must always propagate or the fiber can't be stopped. *)
let ignore_errors ~default f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | _ -> default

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
