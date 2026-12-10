(* Getting text out of documents: pdftotext for text PDFs, plain text
   files as they are, and page-by-page vision OCR for scans. *)

open Types

val tmp_dir         : data_dir:string -> string
val make_work_dir   : data_dir:string -> doc_hash -> string
val extract_text    : env:Eio_unix.Stdenv.base -> pdf_path:string -> out_dir:string -> string
val nonws           : string -> int
val page_count      : env:Eio_unix.Stdenv.base -> pdf_path:string -> int
val render_page     : env:Eio_unix.Stdenv.base -> pdf_path:string -> out_dir:string -> page_n:int -> string
val ocr_page :
  env:Eio_unix.Stdenv.base ->
  cfg:config ->
  backend:llm_backend ->
  page_n:int ->
  string ->
  (string, string) result
val looks_like_text : string -> bool
val read_file_text  : env:Eio_unix.Stdenv.base -> string -> string
val min_nonws       : int

(* Programs run on PDFs that aren't on PATH, with the package each is in. *)
val missing_tools   : unit -> (string * string) list
