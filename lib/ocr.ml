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

let extract_text ~env ~sw ~pdf_path ~out_dir =
  let mgr      = Eio.Stdenv.process_mgr env in
  let cwd      = Eio.Stdenv.cwd env in
  let fs       = Eio.Stdenv.fs env in
  let null     = Eio.Path.open_out ~sw ~append:false ~create:`Never
                   Eio.Path.(fs / "/dev/null") in
  let out_file = Filename.concat out_dir "extracted.txt" in
  (* pdftotext produces properly reflowed text; mutool draw -F text outputs
     in visual/draw order which breaks hyphenated academic PDFs character-by-character *)
  (try Eio.Process.run mgr ~stdout:null ~stderr:null
         ["pdftotext"; "-nopgbrk"; "-enc"; "UTF-8"; pdf_path; out_file]
   with _ -> ());
  (try Eio.Path.load Eio.Path.(cwd / out_file) with _ -> "")

let nonws s =
  String.fold_left (fun n c ->
    match c with ' '|'\t'|'\n'|'\r' -> n | _ -> n + 1) 0 s

(* --- Vision OCR (scanned PDFs) --- *)

let render_pages ~env ~sw ~pdf_path ~out_dir =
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

let ocr_page ~env ~sw ~cfg ~page_n path =
  ignore page_n;
  match encode_image ~env path with
  | exception exn ->
    Printf.eprintf "  encode error page %d: %s\n%!" page_n (Printexc.to_string exn);
    None
  | b64 ->
    let opts = Ollama.{
      (default_generate_opts ~model:cfg.ocr_model
         ~prompt:"Extract all text from this page. Output only the text, no commentary.") with
      images = [b64];
    } in
    (match Ollama.generate ~env ~sw ~base_url:cfg.ollama_url opts with
    | Error e ->
      Printf.eprintf "  OCR error page %d: %s\n%!" page_n e; None
    | Ok content ->
      Some { page_n; file_path = path; content })

(* --- Plain text reading --- *)

let looks_like_text path =
  try
    let ic  = open_in_bin path in
    let len = min 512 (in_channel_length ic) in
    let buf = Bytes.create len in
    really_input ic buf 0 len;
    close_in ic;
    not (Bytes.contains buf '\000')
  with _ -> false

let read_file_text ~env path =
  try
    if Filename.is_relative path then
      Eio.Path.load Eio.Path.(Eio.Stdenv.cwd env / path)
    else
      Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / String.sub path 1 (String.length path - 1))
  with _ -> ""

(* --- Cleanup --- *)

let rm_rf ~env ~sw dir =
  let mgr = Eio.Stdenv.process_mgr env in
  let fs  = Eio.Stdenv.fs env in
  let null = Eio.Path.open_out ~sw ~append:false
               ~create:`Never Eio.Path.(fs / "/dev/null") in
  (try Eio.Process.run mgr ~stdout:null ~stderr:null ["rm"; "-rf"; dir]
   with _ -> ())

let min_nonws = 300
