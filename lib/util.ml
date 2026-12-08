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
