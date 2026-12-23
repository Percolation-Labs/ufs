(* Real-disk durability tests for Raft_wal, atomic Disk_meta v4, Disk_store
   Raft application, Raft_command, and streaming Raft_snapshot install. *)

open Recollect
open Raft_core

let assert_true msg c = if not c then failwith ("ASSERT FAILED: " ^ msg)

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let dir = Printf.sprintf "%s/%s-%d-%d" base prefix (Unix.getpid ()) (Random.int 1_000_000) in
  Unix.mkdir dir 0o755;
  dir

let mk_input ?(req = "req-1") ?(ts = 1000L) ?(payload = {|{"v":1}|}) key : Disk_store.append_input =
  {
    request_id = req;
    commit_ts_ms = ts;
    valid_from_ms = ts;
    valid_to_ms = None;
    entity_type = "order";
    key;
    kind = Frame.Live;
    schema = "uf.topic:orders@1";
    author = "uf:test";
    basis = [];
    refs = [];
    payload; expected_rev = None; expected_lsn = None;
  }

let test_raft_wal_durability_and_fail_closed () =
  let dir = make_temp_dir "ufs-wal" in
  let wal =
    match Raft_wal.open_wal ~dir ~initial_voters:[ 1L; 2L; 3L ] () with
    | Ok w -> w
    | Error e -> failwith ("open_wal init: " ^ e)
  in
  let e1 = { term = 1L; index = 1L; kind = Normal "p1" } in
  let e2 = { term = 1L; index = 2L; kind = Normal "p2" } in
  let hs = { term = 1L; vote = Some 1L; commit = 1L } in
  (match Raft_wal.persist wal ~hard_state:(Some hs) ~entries:[ e1; e2 ] ~snapshot:None ~conf_state:None ~sync:true with
  | Ok (2L, 1L) -> ()
  | _ -> failwith "persist failed");
  Raft_wal.close wal;
  (* Append uncommitted torn tail past entry 2 (commit = 1) -> must truncate cleanly. *)
  let lp = Filename.concat dir "raft_log.rcl" in
  let fd = Unix.openfile lp [ Unix.O_WRONLY; Unix.O_APPEND ] 0o644 in
  ignore (Unix.write_substring fd "\x00\x00\x00\x99garbage" 0 11);
  Unix.close fd;
  let wal2 =
    match Raft_wal.open_wal ~dir ~initial_voters:[ 1L; 2L; 3L ] () with
    | Ok w -> w
    | Error e -> failwith ("reopen after uncommitted torn tail: " ^ e)
  in
  assert_true "reopened commit = 1" ((Raft_wal.hard_state wal2).commit = 1L);
  assert_true "reopened last_index = 2" (Raft_wal.last_index wal2 = 2L);
  (* Compaction *)
  let snap =
    {
      index = 1L;
      term = 1L;
      conf_state = Raft_wal.conf_state wal2;
      lineage = "lin-1";
      committed_lsn = 1L;
      manifest_digest = "dig-1";
    }
  in
  (match Raft_wal.compact wal2 ~snapshot:snap with
  | Ok () -> ()
  | Error e -> failwith ("compact failed: " ^ e));
  assert_true "first_index advanced to 2" (Raft_wal.first_index wal2 = 2L);
  Raft_wal.close wal2;
  (* Corrupt raft_state.rcl -> must fail closed! *)
  let sp = Filename.concat dir "raft_state.rcl" in
  let sfd = Unix.openfile sp [ Unix.O_RDWR ] 0o644 in
  ignore (Unix.lseek sfd 10 Unix.SEEK_SET);
  ignore (Unix.write_substring sfd "\xff\xff" 0 2);
  Unix.close sfd;
  (match Raft_wal.open_wal ~dir ~initial_voters:[ 1L; 2L; 3L ] () with
  | Error _ -> ()
  | Ok _ -> failwith "corrupt raft_state.rcl must fail closed");
  (* Missing raft_state.rcl with raft_log.rcl present -> must fail closed! *)
  Unix.unlink sp;
  (match Raft_wal.open_wal ~dir ~initial_voters:[ 1L; 2L; 3L ] () with
  | Error _ -> ()
  | Ok _ -> failwith "missing raft_state.rcl must fail closed");
  Printf.printf "  [PASS] Raft_wal persistence, uncommitted tail trim, compaction & fail-closed\n%!"

let test_disk_store_raft_apply_and_atomic_meta () =
  let dir = make_temp_dir "ufs-raft-store" in
  let lin = "cluster-fixed-lineage-01" in
  let store =
    match Disk_store.open_store ~dir ~stream:"orders" ~lineage:lin () with
    | Ok s -> s
    | Error e -> failwith ("open_store: " ^ e)
  in
  (* Leader no-op advances applied cursor atomically with zero LSN change. *)
  assert_true "no-op returns []" (Disk_store.apply_raft_batch store ~raft_index:1L ~raft_term:2L [] = []);
  assert_true "cursor is (1,2)" (Disk_store.applied_raft_cursor store = (1L, 2L));
  (* Missing request_id rejected in replicated mode, cursor still advances. *)
  (match Disk_store.apply_raft_batch store ~raft_index:2L ~raft_term:2L [ mk_input ~req:"" "k0" ] with
  | [ Disk_store.Rejected _ ] -> ()
  | _ -> failwith "expected Rejected for empty request_id");
  assert_true "cursor advanced to (2,2)" (Disk_store.applied_raft_cursor store = (2L, 2L));
  (* Canonical batch apply stamps raft_term as frame.epoch and lineage. *)
  let batch = [ mk_input ~req:"r1" "k1"; mk_input ~req:"r2" "k2" ] in
  let encoded =
    match Raft_command.encode_batch batch with Ok b -> b | Error e -> failwith e
  in
  let decoded =
    match Raft_command.decode_batch encoded with Ok xs -> xs | Error e -> failwith e
  in
  (match Disk_store.apply_raft_batch store ~raft_index:3L ~raft_term:4L decoded with
  | [ Disk_store.Committed r1; Disk_store.Committed r2 ] ->
      assert_true "r1 epoch = raft_term 4" (r1.epoch = 4L && r1.lineage = lin && r1.lsn = 1L);
      assert_true "r2 epoch = raft_term 4" (r2.epoch = 4L && r2.lsn = 2L)
  | _ -> failwith "expected two committed receipts");
  assert_true "cursor is (3,4)" (Disk_store.applied_raft_cursor store = (3L, 4L));
  Disk_store.close store;
  (* Lineage mismatch must fail closed. *)
  (match Disk_store.open_store ~dir ~stream:"orders" ~lineage:"wrong-lineage" () with
  | Error _ -> ()
  | Ok s ->
      Disk_store.close s;
      failwith "lineage mismatch must fail closed");
  (* Reopen restores exact cursor and deduplicates retry. *)
  let store2 =
    match Disk_store.open_store ~dir ~stream:"orders" ~lineage:lin () with
    | Ok s -> s
    | Error e -> failwith ("reopen: " ^ e)
  in
  assert_true "reopened cursor is (3,4)" (Disk_store.applied_raft_cursor store2 = (3L, 4L));
  (match Disk_store.apply_raft_batch store2 ~raft_index:4L ~raft_term:4L [ mk_input ~req:"r1" "k1" ] with
  | [ Disk_store.Committed r ] -> assert_true "deduplicated retry" (r.deduplicated && r.lsn = 1L)
  | _ -> failwith "expected dedup");
  Disk_store.close store2;
  Printf.printf "  [PASS] Atomic Disk_meta v4, cluster lineage, term-as-epoch & idempotent replay\n%!"

let test_streaming_segment_snapshot () =
  let d1 = make_temp_dir "ufs-snap-src" in
  let d2 = make_temp_dir "ufs-snap-dst" in
  let lin = "cluster-snap-lineage" in
  let s1 =
    match Disk_store.open_store ~dir:d1 ~stream:"s" ~lineage:lin ~max_segment_bytes:512 () with
    | Ok s -> s
    | Error e -> failwith e
  in
  let s2 =
    match Disk_store.open_store ~dir:d2 ~stream:"s" ~lineage:lin ~max_segment_bytes:512 () with
    | Ok s -> s
    | Error e -> failwith e
  in
  (* Commit identical prefix into both so segment 1 is shared and rolled! *)
  let payload = String.make 180 'a' in
  let shared = List.init 3 (fun i -> mk_input ~req:(Printf.sprintf "sh-%d" i) ~payload (Printf.sprintf "k-%d" i)) in
  ignore (Disk_store.apply_raft_batch s1 ~raft_index:1L ~raft_term:1L shared);
  ignore (Disk_store.apply_raft_batch s2 ~raft_index:1L ~raft_term:1L shared);
  (* Leader advances further, rolling additional segments. *)
  let extra = List.init 4 (fun i -> mk_input ~req:(Printf.sprintf "ex-%d" i) ~payload (Printf.sprintf "e-%d" i)) in
  ignore (Disk_store.apply_raft_batch s1 ~raft_index:5L ~raft_term:2L extra);
  let total_segs = List.length (Disk_store.segment_extents s1) in
  assert_true "multiple segments rolled" (total_segs >= 2);
  let cs = { voters = [ 1L; 2L; 3L ]; learners = []; voters_outgoing = []; learners_next = []; auto_leave = false } in
  let manifest, meta =
    match Raft_snapshot.export_manifest ~dir:d1 s1 ~raft_index:5L ~raft_term:2L ~conf_state:cs with
    | Ok pair -> pair
    | Error e -> failwith ("export_manifest: " ^ e)
  in
  assert_true "meta matches manifest" (meta.index = 5L && meta.committed_lsn = 7L);
  let encoded = Raft_snapshot.encode_manifest manifest in
  let decoded =
    match Raft_snapshot.decode_manifest encoded with Ok m -> m | Error e -> failwith e
  in
  (* Tampered chunk must fail verification without corrupting destination. *)
  (match
     Raft_snapshot.install_from_chunks ~dir:d2 ~max_segment_bytes:512 ~store:s2 ~manifest:decoded
       ~chunk_size:64 ~fetch_chunk:(fun ~segment:_ ~offset:_ ~length -> Ok (String.make length 'Z')) ()
   with
  | Error _ -> ()
  | Ok _ -> failwith "tampered snapshot chunk must fail");
  (* Valid chunked install must skip already-matching sealed segments! *)
  let s2_new, fetched =
    match
      Raft_snapshot.install_from_chunks ~dir:d2 ~max_segment_bytes:512 ~store:s2 ~manifest:decoded
        ~chunk_size:64 ~fetch_chunk:(Raft_snapshot.read_segment_chunk ~dir:d1) ()
    with
    | Ok pair -> pair
    | Error e -> failwith ("install_from_chunks: " ^ e)
  in
  assert_true "skipped at least 1 matching local sealed segment" (fetched < total_segs);
  assert_true "reopened cursor matches snapshot" (Disk_store.applied_raft_cursor s2_new = (5L, 2L));
  let v1 = Disk_store.verify_disk s1 and v2 = Disk_store.verify_disk s2_new in
  assert_true "byte-for-byte digest parity after snapshot" (v1 = v2);
  Disk_store.close s1;
  Disk_store.close s2_new;
  Printf.printf "  [PASS] Streaming sealed-segment snapshot skipped matching segments (%d/%d fetched) & digest parity\n%!" fetched total_segs

let () =
  Random.self_init ();
  Printf.printf "=== Raft Durable Storage & Snapshot Suite ===\n%!";
  test_raft_wal_durability_and_fail_closed ();
  test_disk_store_raft_apply_and_atomic_meta ();
  test_streaming_segment_snapshot ();
  Printf.printf "ALL RAFT STORAGE TESTS PASSED.\n%!"
