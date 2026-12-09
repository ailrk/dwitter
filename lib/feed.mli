(* RSS and Atom parsing. *)

type item = {
  id : string;
  title : string;
  link : string;
  date : string;
  summary : string;
  content : string;
}
val parse : string -> item list
