open Recollect

let acquire dir =
  match Store_lock.acquire ~dir with Ok t -> t | Error e -> failwith e

let refused dir =
  match Store_lock.acquire ~dir with
  | Error _ -> ()
  | Ok t ->
      Store_lock.release t;
      failwith "UFS-OWNER-1: second writer admitted"

let child f =
  match Unix.fork () with
  | 0 -> (
      try
        f ();
        exit 0
      with _ -> exit 1)
  | pid ->
      let _, status = Unix.waitpid [] pid in
      assert (status = Unix.WEXITED 0)

let death_releases path =
  let rd, wr = Unix.pipe () in
  let pid = Unix.fork () in
  if pid = 0 then (
    Unix.close rd;
    ignore (acquire path);
    ignore (Unix.write wr (Bytes.of_string "1") 0 1);
    while true do
      Unix.pause ()
    done)
  else (
    Unix.close wr;
    Fun.protect
      ~finally:(fun () ->
        Unix.close rd;
        Unix.kill pid Sys.sigkill;
        ignore (Unix.waitpid [] pid))
      (fun () ->
        let ready = Bytes.create 1 in
        assert (Unix.read rd ready 0 1 = 1);
        refused path);
    let recovered = acquire path in
    Store_lock.release recovered)

let () =
  let path = Filename.temp_file "ufs-lock-" "" in
  Unix.unlink path;
  Unix.mkdir path 0o700;
  let alias = path ^ "-alias" in
  Fun.protect
    ~finally:(fun () ->
      Unix.unlink alias;
      Unix.unlink (Filename.concat path ".writer.lock");
      Unix.rmdir path)
    (fun () ->
      Unix.symlink path alias;
      let token = acquire path in
      refused path;
      refused alias;
      child (fun () ->
          refused path;
          Store_lock.release token;
          refused path);
      Store_lock.release token;
      Store_lock.release token;
      let next = acquire alias in
      Store_lock.release next;
      death_releases path);
  print_endline
    "UFS-OWNER-1: same-process, aliases, fork, release and death passed"
