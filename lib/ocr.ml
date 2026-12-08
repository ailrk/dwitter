open Types

let make_work_dir ~env pdf_path =
  let cwd  = Eio.Stdenv.cwd env in
  let base = Filename.basename pdf_path |> Filename.remove_extension in
  let safe = String.map (fun c ->
    match c with 'a'..'z'|'A'..'Z'|'0'..'9'|'-'|'_' -> c | _ -> '_') base in
  let dir  = Filename.concat "_cache/tmp" safe in
  (try Eio.Path.mkdir ~perm:0o755 Eio.Path.(cwd / "_cache/tmp") with _ -> ());
  (try Eio.Path.mkdir ~perm:0o755 Eio.Path.(cwd / dir)          with _ -> ());
  dir

(* --- Text extraction (text-based PDFs) --- *)

(* Each helper below opens /dev/null in its own switch so the fd is closed
   on return (the caller's switch lives as long as the program). *)
let extract_text ~env ~pdf_path ~out_dir =
  Eio.Switch.run @@ fun sw ->
  let mgr      = Eio.Stdenv.process_mgr env in
  let cwd      = Eio.Stdenv.cwd env in
  let fs       = Eio.Stdenv.fs env in
  let null     = Eio.Path.open_out ~sw ~append:false ~create:`Never
                   Eio.Path.(fs / "/dev/null") in
  let out_file = Filename.concat out_dir "extracted.txt" in
  (* pdftotext produces properly reflowed text; mutool draw -F text outputs
     in visual/draw order which breaks hyphenated academic PDFs character-by-character *)
  Util.ignore_errors ~default:() (fun () ->
    Eio.Process.run mgr ~stdout:null ~stderr:null
      ["pdftotext"; "-nopgbrk"; "-enc"; "UTF-8"; pdf_path; out_file]);
  Util.ignore_errors ~default:"" (fun () -> Eio.Path.load Eio.Path.(cwd / out_file))

let nonws s =
  String.fold_left (fun n c ->
    match c with ' '|'\t'|'\n'|'\r' -> n | _ -> n + 1) 0 s

(* --- Vision OCR (scanned PDFs) --- *)

let render_pages ~env ~pdf_path ~out_dir =
  Eio.Switch.run @@ fun sw ->
  let mgr  = Eio.Stdenv.process_mgr env in
  let cwd  = Eio.Stdenv.cwd env in
  let fs   = Eio.Stdenv.fs env in
  let null = Eio.Path.open_out ~sw ~append:false ~create:`Never
               Eio.Path.(fs / "/dev/null") in
  let tmpl = Filename.concat out_dir "page-%d.png" in
  Eio.Process.run mgr ~stdout:null ~stderr:null
    ["mutool"; "draw"; "-o"; tmpl; "-r"; "150"; pdf_path];
  let entries = Eio.Path.read_dir Eio.Path.(cwd / out_dir) in
  entries
  |> List.filter (fun f -> Filename.check_suffix f ".png")
  |> List.sort String.compare
  |> List.map (Filename.concat out_dir)

let encode_image ~env path =
  let cwd = Eio.Stdenv.cwd env in
  Base64.encode_exn (Eio.Path.load Eio.Path.(cwd / path))

let ocr_page ~env ~cfg ~page_n path =
  ignore page_n;
  match encode_image ~env path with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn ->
    Error (Printf.sprintf "encode error page %d: %s" page_n (Printexc.to_string exn))
  | b64 ->
    let opts = Ollama.{
      (default_generate_opts ~model:cfg.ocr_model
         ~prompt:"Extract all text from this page. Output only the text, no commentary.") with
      images = [b64];
    } in
    (match Ollama.generate ~env ~base_url:cfg.ollama_url opts with
    | Error e -> Error (Printf.sprintf "OCR error page %d: %s" page_n e)
    | Ok content -> Ok { page_n; file_path = path; content })

(* --- Plain text reading --- *)

(* A PDF's header is often pure ASCII ("%PDF-1.4 %...obj <<..."), so the
   absence of NUL bytes alone does not make a file text.  The spec allows the
   "%PDF-" marker anywhere in the first 1024 bytes. *)
let sniff_text path =
  try
    let ic  = open_in_bin path in
    let len = min 1024 (in_channel_length ic) in
    let buf = really_input_string ic len in
    close_in ic;
    let is_pdf =
      try ignore (Str.search_forward (Str.regexp_string "%PDF-") buf 0); true
      with Not_found -> false
    in
    not is_pdf && not (String.contains buf '\000')
  with _ -> false

(* The extension decides when it is known (a note *about* PDFs that mentions
   "%PDF-" is still text); content sniffing only for anything else. *)
let looks_like_text path =
  match String.lowercase_ascii (Filename.extension path) with
  | ".pdf" -> false
  | ".md" | ".markdown" | ".txt" | ".text" | ".rst" | ".org" -> true
  | _ -> sniff_text path

let read_file_text ~env path =
  Util.ignore_errors ~default:"" (fun () ->
    if Filename.is_relative path then
      Eio.Path.load Eio.Path.(Eio.Stdenv.cwd env / path)
    else
      Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / String.sub path 1 (String.length path - 1)))

(* --- Cleanup --- *)

let rm_rf ~env dir =
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let fs  = Eio.Stdenv.fs env in
  let null = Eio.Path.open_out ~sw ~append:false
               ~create:`Never Eio.Path.(fs / "/dev/null") in
  Util.ignore_errors ~default:() (fun () ->
    Eio.Process.run mgr ~stdout:null ~stderr:null ["rm"; "-rf"; dir])

let min_nonws = 300
