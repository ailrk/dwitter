let with_mutex m f =
  Eio.Mutex.lock m;
  Fun.protect ~finally:(fun () -> Eio.Mutex.unlock m) f

(* Run [f], returning [default] on any error — except Eio cancellation, which
   must always propagate or the fiber can't be stopped. *)
let ignore_errors ~default f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | _ -> default

let with_semaphore s f =
  Eio.Semaphore.acquire s;
  Fun.protect ~finally:(fun () -> Eio.Semaphore.release s) f
