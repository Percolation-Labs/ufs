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
