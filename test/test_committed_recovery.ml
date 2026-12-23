open Recollect

let ok = function Ok x -> x | Error e -> failwith e

let input request_id : Disk_store.append_input =
  {
    request_id;
    commit_ts_ms = 1L;
    valid_from_ms = 1L;
    valid_to_ms = None;
    entity_type = "item";
    key = request_id;
    kind = Frame.Live;
    schema = "test.record@1";
    author = "test";
    basis = [];
    refs = [];
    payload = "value"; expected_rev = None; expected_lsn = None;
  }

let append s id =
  match Disk_store.append s (input id) with
  | Disk_store.Committed _ -> ()
  | _ -> failwith "append failed"

let read p = In_channel.with_open_bin p In_channel.input_all

let cleanup dir =
  at_exit (fun () ->
      Array.iter
        (fun name ->
          let p = Filename.concat dir name in
          try if Sys.is_directory p then Unix.rmdir p else Unix.unlink p
          with _ -> ())
        (Sys.readdir dir);
      Unix.rmdir dir)

let () =
  let dir = Filename.temp_file "recovery" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  cleanup dir;
  let s = ok (Disk_store.open_store ~dir ()) in
  List.iter (append s) [ "a"; "b"; "c" ];
  let path = (Disk_store.stats s).segment_path in
  Disk_store.close s;
  let fd = Unix.openfile path [ Unix.O_RDWR ] 0 in
  ignore (Unix.lseek fd 8 Unix.SEEK_SET);
  ignore (Unix.write fd (Bytes.make 1 '\255') 0 1);
  Unix.close fd;
  let before = read path and metadata = read (Filename.concat dir "meta.rcl") in
  (match Disk_store.open_store ~dir () with
  | Error _ -> ()
  | Ok s ->
      Disk_store.close s;
      failwith "committed corruption accepted");
  let lock = ok (Store_lock.acquire ~dir) in
  Store_lock.release lock;
  assert (read path = before);
  assert (read (Filename.concat dir "meta.rcl") = metadata);
  Printf.printf
    "UFS-RECOVER-1: committed corruption refuses without altering files\n"

let () =
  let dir = Filename.temp_file "recovery-failure" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  cleanup dir;
  let s = ok (Disk_store.open_store ~dir ()) in
  append s "first";
  let meta = Filename.concat dir "meta.rcl" in
  let saved = meta ^ ".saved" in
  Unix.rename meta saved;
  Unix.mkdir meta 0o700;
  let inp = input "uncertain" in
  (match Disk_store.append s inp with
  | Disk_store.Unresolved _ -> ()
  | _ -> failwith "publication failure must be unresolved");
  (match Disk_store.append s { inp with request_id = "later" } with
  | Disk_store.Unresolved _ -> ()
  | _ -> failwith "failed handle must be fenced");
  assert (Result.is_error (Disk_store.verify_disk s));
  Disk_store.close s;
  Unix.rmdir meta;
  Unix.rename saved meta;
  let reopened = ok (Disk_store.open_store ~dir ()) in
  assert ((Disk_store.stats reopened).record_count = 1);
  (match Disk_store.append reopened inp with
  | Disk_store.Committed r -> assert (r.lsn = 2L)
  | _ -> failwith "retry after recovery failed");
  Disk_store.close reopened;
  Printf.printf
    "UFS-RECOVER-1: publication failure fences; reopen discards uncommitted \
     suffix; retry commits\n"

let legacy_meta meta =
  let modern = read meta in
  let legacy =
    Bytes.of_string (String.sub modern 0 (String.length modern - 8))
  in
  Bytes.set legacy 5 (Char.chr 1);
  let body = Bytes.length legacy - 4 in
  Bytes.set_int32_be legacy body (Crc.crc32c (Bytes.sub_string legacy 0 body));
  legacy

let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s)

let () =
  let dir = Filename.temp_file "recovery-legacy" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  cleanup dir;
  let s = ok (Disk_store.open_store ~dir ()) in
  append s "first";
  let path = (Disk_store.stats s).segment_path in
  Disk_store.close s;
  let meta = Filename.concat dir "meta.rcl" in
  let legacy = legacy_meta meta in
  write meta (Bytes.to_string legacy);
  let original = read path in
  write path (original ^ "incomplete");
  (match Disk_store.open_store ~dir () with
  | Error _ -> ()
  | Ok s ->
      Disk_store.close s;
      failwith "invalid legacy tail accepted");
  assert (read path = original ^ "incomplete");
  assert (read meta = Bytes.to_string legacy);
  write path original;
  let s = ok (Disk_store.open_store ~dir ()) in
  assert ((Disk_store.stats s).record_count = 1);
  Disk_store.close s;
  assert ((read meta).[5] = '\002');
  write path (String.sub original 0 (String.length original - 1));
  let before = read path in
  (match Disk_store.open_store ~dir () with
  | Error _ -> ()
  | Ok s ->
      Disk_store.close s;
      failwith "missing committed byte accepted");
  assert (read path = before);
  Printf.printf
    "UFS-RECOVER-1: legacy migration requires complete validation; committed \
     truncation refuses\n"

let () =
  let dir = Filename.temp_file "recovery-fork" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  cleanup dir;
  let s = ok (Disk_store.open_store ~dir ()) in
  append s "parent";
  match Unix.fork () with
  | 0 ->
      let refused =
        match Disk_store.append s (input "child") with
        | Disk_store.Unresolved _ -> true
        | _ -> false
      in
      let verified = Result.is_error (Disk_store.verify_disk s) in
      Unix._exit (if refused && verified then 0 else 1)
  | pid ->
      let _, status = Unix.waitpid [] pid in
      assert (status = Unix.WEXITED 0);
      append s "parent-again";
      Disk_store.close s;
      let reopened = ok (Disk_store.open_store ~dir ()) in
      assert ((Disk_store.stats reopened).record_count = 2);
      Disk_store.close reopened;
      Printf.printf "UFS-OWNER-1: inherited handles cannot write or verify\n"
