let with_mutex m f =
  Eio.Mutex.lock m;
  Fun.protect ~finally:(fun () -> Eio.Mutex.unlock m) f

let with_semaphore s f =
  Eio.Semaphore.acquire s;
  Fun.protect ~finally:(fun () -> Eio.Semaphore.release s) f
