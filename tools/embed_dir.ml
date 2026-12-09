(* embed_dir DIR: print an OCaml module holding every file under DIR,
   as [files : (string * string) list] of (path relative to DIR, contents). *)

let rec walk dir rel =
  Sys.readdir (Filename.concat dir rel)
  |> Array.to_list
  |> List.sort compare
  |> List.concat_map (fun name ->
       let rel = if rel = "" then name else rel ^ "/" ^ name in
       if Sys.is_directory (Filename.concat dir rel) then walk dir rel else [rel])

let () =
  let dir = Sys.argv.(1) in
  print_string "(* Generated from the web directory by tools/embed_dir.ml. *)\n\nlet files = [\n";
  List.iter (fun rel ->
      let contents = In_channel.with_open_bin (Filename.concat dir rel) In_channel.input_all in
      Printf.printf "  (%S,\n   %S);\n" rel contents)
    (walk dir "");
  print_string "]\n"
