(* RSS and Atom parsing. *)

type item = {
  id      : string;   (* guid / atom:id, else the link, else title + date *)
  title   : string;   (* plain text *)
  link    : string;
  date    : string;   (* as written in the feed; "" if none *)
  summary : string;   (* HTML (description / summary) *)
  content : string;   (* HTML (content:encoded / atom content); "" if none *)
}

val parse : string -> item list
