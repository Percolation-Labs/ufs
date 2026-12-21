type t = {
  key : int * int;
  fd : Unix.file_descr;
  pid : int;
  mutable released : bool;
}

let held = Hashtbl.create 8
let owner_pid = ref (Unix.getpid ())
let mutex = Mutex.create ()
let close fd = try Unix.close fd with Unix.Unix_error _ -> ()

let synchronized f =
  Mutex.lock mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock mutex) f

let reset_after_fork () =
  let pid = Unix.getpid () in
  if pid <> !owner_pid then (
    Hashtbl.iter
      (fun _ token ->
        close token.fd;
        token.released <- true)
      held;
    Hashtbl.clear held;
    owner_pid := pid)

let acquire ~dir =
  synchronized (fun () ->
      reset_after_fork ();
      try
        let stat = Unix.stat dir in
        let key = (stat.Unix.st_dev, stat.Unix.st_ino) in
        if stat.Unix.st_kind <> Unix.S_DIR then
          Error "store path is not a directory"
        else if Hashtbl.mem held key then
          Error "store already owned by this process"
        else
          let fd =
            Unix.openfile
              (Filename.concat dir ".writer.lock")
              [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC ]
              0o600
          in
          try
            Unix.lockf fd Unix.F_TLOCK 0;
            let token = { key; fd; pid = Unix.getpid (); released = false } in
            Hashtbl.add held key token;
            Ok token
          with exn ->
            close fd;
            raise exn
      with Unix.Unix_error (err, fn, _) ->
        Error
          (Printf.sprintf "store ownership (%s): %s" fn (Unix.error_message err)))

let release token =
  synchronized (fun () ->
      reset_after_fork ();
      if not token.released then (
        token.released <- true;
        close token.fd;
        if token.pid = Unix.getpid () then Hashtbl.remove held token.key))
