open Types

(* Scratch dir for one doc's extraction / rendered pages, named by its
   content hash: unique per doc, independent of the file name (which may be
   non-ASCII, very long, or change on rename) and of the backend. *)
let tmp_dir ~data_dir = Filename.concat data_dir "tmp"

let make_work_dir ~data_dir (DocHash h : doc_hash) =
  let dir = Filename.concat (tmp_dir ~data_dir) h in
  Util.mkdir_p dir;
  dir

(* --- Running the PDF tools --- *)

(* [f mgr fs null]: a process manager, the file system, and /dev/null
   opened for a process's output — in a switch of its own, so the fd is
   closed on return (the caller's switch lives as long as the program). *)
let with_dev_null ~env f =
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let fs = Eio.Stdenv.fs env in
  let null = Eio.Path.open_out ~sw ~append:false ~create:`Never Eio.Path.(fs / "/dev/null") in
  f mgr fs null

(* --- Text extraction (text-based PDFs) --- *)

(* pdftotext produces properly reflowed text; mutool draw -F text outputs
   in visual/draw order, which breaks hyphenated academic PDFs character by
   character.  Each page ends with a form feed, so a quote can be told its
   page (Cite). *)
let extract_text ~env ~pdf_path ~out_dir =
  with_dev_null ~env @@ fun mgr fs null ->
  let out_file = Filename.concat out_dir "extracted.txt" in
  let run () =
    Eio.Process.run mgr ~stdout:null ~stderr:null
      [ "pdftotext"; "-enc"; "UTF-8"; pdf_path; out_file ]
  in
  Util.ignore_errors ~default:() run;
  Util.ignore_errors ~default:"" (fun () -> Eio.Path.load Eio.Path.(fs / out_file))

(* Characters that aren't white space (a page break is). *)
let nonws s =
  let counts = function
    | ' ' | '\t' | '\n' | '\r' | '\x0c' -> 0
    | _ -> 1
  in
  String.fold_left (fun n c -> n + counts c) 0 s

(* --- Vision OCR (scanned PDFs) --- *)

(* Pages are rendered one at a time, by the OCR task that reads it, and
   deleted after: a book waiting for OCR holds no images, only its PDF. *)

(* Number of pages, from the PDF's page tree ("Pages: N" in pdfinfo's
   output): nothing is drawn. *)
let page_count ~env ~pdf_path =
  with_dev_null ~env @@ fun mgr _fs null ->
  let out = Eio.Process.parse_out mgr ~stderr:null Eio.Buf_read.take_all [ "pdfinfo"; pdf_path ] in
  let pages_of line =
    match String.index_opt line ':' with
    | Some i when String.trim (String.sub line 0 i) = "Pages" ->
        let value = String.sub line (i + 1) (String.length line - i - 1) in
        int_of_string_opt (String.trim value)
    | _ -> None
  in
  match List.find_map pages_of (String.split_on_char '\n' out) with
  | Some n when n > 0 -> n
  | _ -> failwith "pdfinfo reported no pages"

(* Render page [page_n] (1-based) at 150 dpi -> out_dir/page-<n>.png *)
let render_page ~env ~pdf_path ~out_dir ~page_n =
  with_dev_null ~env @@ fun mgr _fs null ->
  let path = Filename.concat out_dir (Printf.sprintf "page-%d.png" page_n) in
  Eio.Process.run mgr ~stdout:null ~stderr:null
    [ "mutool"; "draw"; "-r"; "150"; "-o"; path; pdf_path; string_of_int page_n ];
  path

let encode_image ~env path =
  Base64.encode_exn (Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / path))

let ocr_prompt = "Extract all text from this page. Output only the text, no commentary."

(* The text on one rendered page, read by the vision model. *)
let ocr_page ~env ~cfg ~backend ~page_n path =
  let read image_b64 =
    Llm.vision ~env (Llm.endpoint cfg backend) ~model:cfg.ocr_model ~prompt:ocr_prompt ~image_b64
    |> Result.map_error (fun e -> Printf.sprintf "OCR error page %d: %s" page_n e)
  in
  match encode_image ~env path with
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn -> Error (Printf.sprintf "encode error page %d: %s" page_n (Printexc.to_string exn))
  | image_b64 -> read image_b64

(* --- Plain text reading --- *)

(* A PDF's header is often pure ASCII ("%PDF-1.4 %...obj <<..."), so the
   absence of NUL bytes alone does not make a file text.  The spec allows the
   "%PDF-" marker anywhere in the first 1024 bytes. *)
let sniff_text path =
  let head () =
    In_channel.with_open_bin path (fun ic ->
      let len = min 1024 (Int64.to_int (In_channel.length ic)) in
      really_input_string ic len)
  in
  match head () with
  | exception _ -> false
  | head ->
      let is_pdf = Util.contains head "%PDF-" in
      (not is_pdf) && not (String.contains head '\000')

(* The extension decides when it is known (a note *about* PDFs that mentions
   "%PDF-" is still text); content sniffing only for anything else. *)
let looks_like_text path =
  match String.lowercase_ascii (Filename.extension path) with
  | ".pdf" -> false
  | ".md" | ".markdown" | ".txt" | ".text" | ".rst" | ".org" -> true
  | _ -> sniff_text path

(* [fs] takes absolute paths as they are and relative ones from the cwd. *)
let read_file_text ~env path =
  Util.ignore_errors ~default:"" (fun () ->
    Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / path))

let min_nonws = 300

(* --- Required tools --- *)

(* The programs run on PDFs, with the package each comes from. *)
let required_tools =
  [ ("pdftotext", "poppler-utils")
  ; ("pdfinfo", "poppler-utils")
  ; ("mutool", "mupdf")
  ]

let on_path prog =
  let executable dir =
    match Unix.access (Filename.concat dir prog) [ Unix.X_OK ] with
    | () -> true
    | exception Unix.Unix_error _ -> false
  in
  Option.value ~default:"" (Sys.getenv_opt "PATH")
  |> String.split_on_char ':'
  |> List.filter (( <> ) "")
  |> List.exists executable

let missing_tools () =
  List.filter (fun (prog, _) -> not (on_path prog)) required_tools
