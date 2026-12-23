(* Atomic endpoint-file publication and Unix-socket lifeline monitor. *)

type t = {
  path : string;
  listen_fd : Unix.file_descr;
  wake_r : Unix.file_descr;
  wake_w : Unix.file_descr;
  stop_flag : bool Atomic.t;
  stopped : bool Atomic.t;
  thread : Thread.t;
}

let close_quiet fd = try Unix.close fd with Unix.Unix_error _ -> ()

let ensure_parent path =
  let dir = Filename.dirname path in
  if dir <> "" && dir <> "." then
    match Disk_io.mkdir_p dir with Ok () -> () | Error msg -> failwith msg

let write_endpoint ~path ~host ~port ~stream ~lineage () =
  ensure_parent path;
  let pid = Unix.getpid () in
  let url = Printf.sprintf "http://%s:%d" host port in
  let body =
    Http_json.json_to_string
      (Http_json.JObject
         [
           ("url", JString url); ("host", JString host);
           ("port", JInt (Int64.of_int port)); ("stream", JString stream);
           ("lineage", JString lineage); ("pid", JInt (Int64.of_int pid));
         ])
    ^ "\n"
  in
  let tmp = Printf.sprintf "%s.tmp.%d" path pid in
  let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600 in
  (try
     Disk_io.write_all fd (Bytes.unsafe_of_string body) 0 (String.length body);
     Disk_io.fsync_fd fd;
     Unix.close fd
   with exn ->
     close_quiet fd;
     (try Unix.unlink tmp with Unix.Unix_error _ -> ());
     raise exn);
  Unix.rename tmp path;
  fun () ->
    let matches_pid =
      try
        let raw = In_channel.with_open_bin path In_channel.input_all in
        match Http_json.Json_parser.parse raw with
        | Ok (Http_json.JObject fields) ->
            List.assoc_opt "pid" fields = Some (Http_json.JInt (Int64.of_int pid))
        | _ -> false
      with _ -> false
    in
    if matches_pid then try Unix.unlink path with Unix.Unix_error _ -> ()

let clear_stale_socket path =
  let exists =
    try ignore (Unix.lstat path); true
    with Unix.Unix_error (Unix.ENOENT, _, _) -> false
  in
  if exists then (
    let probe = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let live =
      Fun.protect ~finally:(fun () -> close_quiet probe) (fun () ->
          try Unix.connect probe (Unix.ADDR_UNIX path); true
          with Unix.Unix_error _ -> false)
    in
    if live then failwith ("lifeline socket already active: " ^ path)
    else try Unix.unlink path with Unix.Unix_error (Unix.ENOENT, _, _) -> ())

let start ~path ~idle_shutdown_ms ~on_idle () =
  ensure_parent path;
  clear_stale_socket path;
  let listen_fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  (try
     Unix.set_close_on_exec listen_fd;
     Unix.bind listen_fd (Unix.ADDR_UNIX path);
     Unix.chmod path 0o600;
     Unix.listen listen_fd 64
   with exn -> close_quiet listen_fd; raise exn);
  let wake_r, wake_w =
    try
      let r, w = Unix.pipe () in
      Unix.set_close_on_exec r; Unix.set_close_on_exec w; (r, w)
    with exn ->
      close_quiet listen_fd;
      (try Unix.unlink path with Unix.Unix_error _ -> ());
      raise exn
  in
  let stop_flag = Atomic.make false in
  let idle_ms = float_of_int (max 0 idle_shutdown_ms) in
  let monitor () =
    let clients = ref [] and idle_since = ref (Some (Unix.gettimeofday ())) in
    let buf = Bytes.create 64 in
    Fun.protect ~finally:(fun () -> List.iter close_quiet !clients) (fun () ->
        let rec loop () =
          if Atomic.get stop_flag then ()
          else
            let ready, _, _ =
              try Unix.select (wake_r :: listen_fd :: !clients) [] [] 0.05
              with Unix.Unix_error (Unix.EINTR, _, _) -> ([], [], [])
            in
            if Atomic.get stop_flag then ()
            else (
              if List.mem listen_fd ready then (
                match Unix.accept listen_fd with
                | cfd, _ ->
                    (try Unix.set_close_on_exec cfd; Unix.set_nonblock cfd with Unix.Unix_error _ -> ());
                    clients := cfd :: !clients;
                    idle_since := None
                | exception Unix.Unix_error _ -> ());
              clients :=
                List.filter
                  (fun cfd ->
                    if not (List.mem cfd ready) then true
                    else
                      match Unix.read cfd buf 0 64 with
                      | 0 -> close_quiet cfd; false
                      | _ -> true
                      | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _) -> true
                      | exception Unix.Unix_error _ -> close_quiet cfd; false)
                  !clients;
              if !clients <> [] then (idle_since := None; loop ())
              else
                let now = Unix.gettimeofday () in
                match !idle_since with
                | None -> idle_since := Some now; loop ()
                | Some t0 when (now -. t0) *. 1000.0 >= idle_ms -> (try on_idle () with _ -> ())
                | Some _ -> loop ())
        in
        loop ())
  in
  let thread = Thread.create monitor () in
  { path; listen_fd; wake_r; wake_w; stop_flag; stopped = Atomic.make false; thread }

let stop t =
  if Atomic.compare_and_set t.stopped false true then (
    Atomic.set t.stop_flag true;
    (try ignore (Unix.write_substring t.wake_w "x" 0 1) with Unix.Unix_error _ -> ());
    (try Thread.join t.thread with _ -> ());
    close_quiet t.listen_fd; close_quiet t.wake_r; close_quiet t.wake_w;
    try Unix.unlink t.path with Unix.Unix_error _ -> ())
