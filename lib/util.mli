(* Small helpers shared by every module: strings, files, Eio. *)

val to_hex           : string -> string
val random_hex       : int -> string
val pbkdf2_sha256    : password:string -> salt:string -> iterations:int -> string
val mkdir_p          : string -> unit
val with_mutex       : Eio.Mutex.t -> (unit -> 'a) -> 'a
val ignore_errors    : default:'a -> (unit -> 'a) -> 'a
val error_message    : exn -> string
val url_encode       : string -> string
val utf8_prefix      : string -> int -> string
val fit_file_name    : ?reserve:int -> uniq:String.t -> stem:string -> string -> string
val remove_tree      : string -> int
(* [dst] made to hold what [src] holds, sub-folders too: each file a hard
   link to its original (copied across filesystems); files already there
   are left.  -> how many files it holds from [src]. *)
val link_tree        : string -> string -> int
val starts_at        : string -> int -> string -> bool   (* [starts_at s i prefix] *)
val contains         : string -> string -> bool
val clip             : int -> string -> string
val elide            : string -> int -> string
val fmt_size         : int -> string
val utf8_decode      : string -> int -> int * int
val codepoints       : string -> (int * int * int) Seq.t   (* (byte offset, codepoint, byte length) *)
val display_width    : string -> int
val truncate_display : string -> int -> string -> string
val iso8601          : float -> string   (* "2026-12-12T10:23:34Z", UTC *)
