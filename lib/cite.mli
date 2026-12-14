(* Where a point comes from: a short quote from its document, and the page
   it is on.  The model is asked for the quote only; dwitter finds it in the
   text itself, so a citation is never invented: a quote that isn't there
   is dropped, and the page is where it was found.

   Pages are told apart in a document's text by form feeds (pdftotext puts
   one at each page's end; OCR'd pages are joined by "\n\x0c").  A text
   without any (a plain text file, or one extracted before pages were
   kept) has quotes but no pages. *)

type t = {
  quote : string;      (* as the model gave it, trimmed *)
  page  : int option;  (* 1-based *)
}

(* The page break OCR'd pages are joined with: as long as the "\n\n" used
   before, so a text's offsets don't move. *)
val page_join : string

(* [quote], found in [text] (from [from], to [until] if given): its offset
   in [text], comparing as people read — case, runs of whitespace, curly
   quotes and a word hyphenated across a line break don't count. *)
val find : ?from:int -> ?until:int -> string -> quote:string -> int option

(* The 1-based page of [offset] in [text]; None when [text] has no page
   breaks. *)
val page_at : string -> int -> int option

(* A point's quote checked against the chunk it came from, at [start] in
   the doc's [text]: the citation, or None when the quote isn't there. *)
val locate : text:string -> start:int -> stop:int -> string -> t option

(* How long a quote may be, in bytes. *)
val max_quote : int
