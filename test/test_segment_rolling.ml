open Recollect

let ok = function Ok x -> x | Error e -> failwith e

let input id : Disk_store.append_input =
  {
    request_id = string_of_int id;
    commit_ts_ms = Int64.of_int id;
    valid_from_ms = 100L;
    valid_to_ms = Some 200L;
    entity_type = "item";
    key = "one";
    kind = Frame.Live;
    schema = "test.record@1";
    author = "test";
    basis = [];
    refs = [];
    payload = String.make 80 'x'; expected_rev = None; expected_lsn = None;
  }

let committed = function
  | Disk_store.Committed r -> r
  | _ -> failwith "expected committed"

let temp () =
  let dir = Filename.temp_file "rolling" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  at_exit (fun () ->
      Array.iter
        (fun n -> try Unix.unlink (Filename.concat dir n) with _ -> ())
        (Sys.readdir dir);
      Unix.rmdir dir);
  dir

let read p = In_channel.with_open_bin p In_channel.input_all
let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s)
let reopen dir = ok (Disk_store.open_store ~dir ~max_segment_bytes:300 ())

let () =
  let dir = temp () in
  let s = reopen dir in
  let inputs = List.init 8 (fun n -> input (n + 1)) in
  List.iter (fun r -> ignore (committed r)) (Disk_store.append_batch s inputs);
  let sealed = Disk_store.sealed_segments s in
  assert (List.length sealed >= 2);
  let count, lsn, digest = ok (Disk_store.verify_disk s) in
  assert (count = 8 && lsn = 8L);
  List.iter
    (fun (i : Disk_segment_index.t) ->
      assert (i.bytes <= 300);
      ignore (ok (Disk_store.segment_frames s ~segment:i.id)))
    sealed;
  assert (
    List.length
      (Disk_store.history_walk s ~entity_type:"item" ~key:"one" ~limit:20)
    = 8);
  Disk_store.close s;
  let s = reopen dir in
  let n, l, h = ok (Disk_store.verify_disk s) in
  assert ((n, l, h) = (count, lsn, digest));
  assert (committed (Disk_store.append s (input 3))).deduplicated;
  assert ((committed (Disk_store.append s (input 9))).lsn = 9L);
  Disk_store.close s;
  let old = Filename.concat dir "seg-00000001.rcl" in
  let original = read old in
  write old (String.sub original 0 (String.length original - 1));
  assert (Result.is_error (Disk_store.open_store ~dir ()));
  assert (read old = String.sub original 0 (String.length original - 1));
  write old original;
  Unix.rename old (old ^ ".saved");
  assert (Result.is_error (Disk_store.open_store ~dir ()));
  Unix.rename (old ^ ".saved") old;
  let s = reopen dir in
  Disk_store.close s;
  Printf.printf
    "rolling: batch boundaries, indexed history, restart/dedup, corrupt and \
     missing committed segments passed\n"

let () =
  let dir = temp () in
  let s = reopen dir in
  let earlier = { (input 1) with valid_from_ms = 0L; valid_to_ms = None } in
  ignore (committed (Disk_store.append s earlier));
  let retract =
    {
      (input 2) with
      kind = Frame.Retract 1L;
      valid_from_ms = 900L;
      valid_to_ms = Some 901L;
    }
  in
  ignore (committed (Disk_store.append s retract));
  ignore (committed (Disk_store.append s (input 3)));
  let candidates = Disk_store.frames_at s ~valid_at:10L in
  assert (List.exists (fun (f : Frame.t) -> f.lsn = 1L) candidates);
  assert (List.exists (fun (f : Frame.t) -> f.lsn = 2L) candidates);
  let first = List.hd (Disk_store.sealed_segments s) in
  let idx = Filename.concat dir (Disk_segment_index.filename first.id) in
  write idx "broken";
  assert (Result.is_error (Disk_store.segment_frames s ~segment:first.id));
  Disk_store.close s;
  let s = reopen dir in
  ignore (ok (Disk_store.segment_frames s ~segment:first.id));
  Disk_store.close s;
  Printf.printf
    "rolling: unbounded intervals/retractions never pruned; invalid derived \
     index refused then rebuilt\n"

let () =
  let dir = temp () in
  let s = reopen dir in
  ignore (committed (Disk_store.append s (input 1)));
  let before = ok (Disk_store.verify_disk s) in
  let meta = Filename.concat dir "meta.rcl" in
  Unix.rename meta (meta ^ ".saved");
  Unix.mkdir meta 0o700;
  let inputs = List.init 6 (fun i -> input (i + 2)) in
  let results = Disk_store.append_batch s inputs in
  assert (
    List.for_all
      (function Disk_store.Unresolved _ -> true | _ -> false)
      results);
  assert (Disk_store.sealed_segments s = []);
  Disk_store.close s;
  Unix.rmdir meta;
  Unix.rename (meta ^ ".saved") meta;
  let s = reopen dir in
  assert (ok (Disk_store.verify_disk s) = before);
  List.iter (fun r -> ignore (committed r)) (Disk_store.append_batch s inputs);
  assert ((Disk_store.stats s).record_count = 7);
  Disk_store.close s;
  Printf.printf
    "rolling: failed multi-file publication stays invisible and retry \
     overwrites only uncommitted orphan segments\n"

let () =
  let dir = temp () in
  let s = reopen dir in
  ignore (committed (Disk_store.append s (input 1)));
  let first = (Disk_store.stats s).disk_bytes in
  Disk_store.close s;
  let s =
    ok
      (Disk_store.open_store ~dir ~max_segment_bytes:300
         ~max_bytes:((2 * first) - 1)
         ())
  in
  (match Disk_store.append s (input 2) with
  | Disk_store.Rejected "storage_full" -> ()
  | _ -> failwith "capacity omitted new segment header");
  assert ((Disk_store.stats s).record_count = 1);
  Disk_store.close s;
  assert (Result.is_error (Disk_store.open_store ~dir ~max_segment_bytes:0 ()));
  Printf.printf
    "rolling: capacity counts all segment headers; invalid limits refuse\n"

let check_pruning s all =
  List.iter
    (fun valid_at ->
      let selected = Disk_store.frames_at s ~valid_at in
      List.iter
        (fun known_at ->
          let project = Reconstruct.reconstruct_at_time ~known_at ~valid_at in
          assert (
            (project all).canonical_hash = (project selected).canonical_hash))
        [ 1L; 2L; 4L ])
    [ 0L; 12L; 22L; 40L; 100L ]

let () =
  let dir = temp () in
  let s = reopen dir in
  List.iter
    (fun n ->
      ignore
        (committed
           (Disk_store.append s
              {
                (input n) with
                valid_from_ms = Int64.of_int (n * 10);
                valid_to_ms = Some (Int64.of_int ((n * 10) + 5));
              })))
    [ 1; 2; 3; 4 ];
  let all = Disk_store.committed_frames s in
  check_pruning s all;
  assert (List.length (Disk_store.frames_at s ~valid_at:0L) < List.length all);
  let ref_edge : Frame.ref_edge =
    {
      edge_kind = "cites";
      target_stream = "default";
      target_type = "item";
      target_key = "one";
      target_rev = Some 1L;
    }
  in
  ignore
    (committed
       (Disk_store.append s
          { (input 5) with refs = [ ref_edge ]; payload = "" }));
  assert (Disk_store.frames_at s ~valid_at:0L = Disk_store.committed_frames s);
  Disk_store.close s;
  Printf.printf
    "rolling: pruned projector parity; reference-bearing history falls back \
     conservatively\n"
