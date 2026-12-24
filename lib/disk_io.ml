let rec write_all (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) :
    unit =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

let rec fsync_fd (fd : Unix.file_descr) : unit =
  try Unix.fsync fd with Unix.Unix_error (Unix.EINTR, _, _) -> fsync_fd fd

let rec ftruncate_fd (fd : Unix.file_descr) (size : int) : unit =
  try Unix.ftruncate fd size
  with Unix.Unix_error (Unix.EINTR, _, _) -> ftruncate_fd fd size

let read_exact_fd (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) :
    bool =
  let rec loop pos rem =
    if rem = 0 then true
    else
      match Unix.read fd buf pos rem with
      | 0 -> false
      | n -> loop (pos + n) (rem - n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop pos rem
  in
  loop ofs len

let fsync_dir dir =
  let fd = Unix.openfile dir [ Unix.O_RDONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> fsync_fd fd)

let rec mkdir_p (dir : string) : (unit, string) result =
  if dir = "" || dir = "." || dir = "/" then Ok ()
  else
    match Unix.stat dir with
    | st ->
        if st.Unix.st_kind = Unix.S_DIR then Ok ()
        else Error (Printf.sprintf "path exists and is not a directory: %s" dir)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> (
        let parent = Filename.dirname dir in
        let parent_res = if parent = dir then Ok () else mkdir_p parent in
        match parent_res with
        | Error _ as e -> e
        | Ok () -> (
            try
              Unix.mkdir dir 0o755;
              fsync_dir parent;
              Ok ()
            with
            | Unix.Unix_error (Unix.EEXIST, _, _) -> (
                match Unix.stat dir with
                | st when st.Unix.st_kind = Unix.S_DIR -> Ok ()
                | _ ->
                    Error
                      (Printf.sprintf "path exists and is not a directory: %s"
                         dir)
                | exception Unix.Unix_error (err, fn, _) ->
                    Error
                      (Printf.sprintf "%s(%s): %s" fn dir
                         (Unix.error_message err)))
            | Unix.Unix_error (err, fn, _) ->
                Error
                  (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err)))
        )
    | exception Unix.Unix_error (err, fn, _) ->
        Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err))

module Fd_pool = struct
  type t = {
    max_open : int;
    mu : Mutex.t;
    mutable entries : (int * Unix.file_descr) list;
    mutable closed : bool;
  }

  let safe_close fd = try Unix.close fd with Unix.Unix_error _ -> ()

  let close p =
    Mutex.lock p.mu;
    let to_close = if p.closed then [] else (p.closed <- true; let xs = p.entries in p.entries <- []; xs) in
    Mutex.unlock p.mu;
    List.iter (fun (_, fd) -> safe_close fd) to_close

  let create ~max_open =
    let p = { max_open = max 1 max_open; mu = Mutex.create (); entries = []; closed = false } in
    Gc.finalise close p;
    p

  let rec take_id id acc = function
    | [] -> (None, List.rev acc)
    | (k, fd) :: tl when k = id -> (Some fd, List.rev_append acc tl)
    | x :: tl -> take_id id (x :: acc) tl

  let rec trim_last acc = function
    | [] -> (None, [])
    | [ (_, fd) ] -> (Some fd, List.rev acc)
    | x :: tl -> trim_last (x :: acc) tl

  let with_fd p ~id ~path f =
    Mutex.lock p.mu;
    let cached =
      if p.closed then None
      else let res, rest = take_id id [] p.entries in p.entries <- rest; res
    in
    Mutex.unlock p.mu;
    let fd = match cached with Some fd -> fd | None -> Unix.openfile path [ Unix.O_RDONLY ] 0 in
    let ok_return = ref true in
    Fun.protect
      ~finally:(fun () ->
        if not !ok_return then safe_close fd
        else (
          Mutex.lock p.mu;
          let evict =
            if p.closed then Some fd
            else (
              p.entries <- (id, fd) :: p.entries;
              if List.length p.entries > p.max_open then (
                let ev, kept = trim_last [] p.entries in
                p.entries <- kept; ev)
              else None)
          in
          Mutex.unlock p.mu;
          Option.iter safe_close evict))
      (fun () ->
        try f fd
        with e -> ok_return := false; raise e)
end
