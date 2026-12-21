open Recollect

let check cond msg =
  if not cond then failwith ("ASSERTION FAILED: " ^ msg)

let must_ok msg = function
  | Ok v -> v
  | Error _ -> failwith ("UNEXPECTED ERROR: " ^ msg)

let test_crc_and_tamper_detection () =
  let seg = Segment.create ~id:1L ~stream:"t" ~epoch:1L in
  let f1 =
    Frame.make ~epoch:1L ~lsn:1L ~prev_key_lsn:None ~rev:1L ~commit_ts_ms:100L
      ~valid_from_ms:100L ~entity_type:"card" ~key:"1" ~prev_frame_crc:0l "v1"
  in
  ignore (must_ok "append f1" (Segment.append seg f1));
  let tampered = { f1 with lsn = 2L; prev_frame_crc = f1.chain_crc; payload = "corrupted" } in
  (match Segment.append seg tampered with
  | Error (Segment.Corrupt_crc 2L) -> ()
  | _ -> failwith "expected Corrupt_crc on tampered payload");
  Printf.printf "  [PASS] crc32c chaining & tamper detection\n"

let test_bitemporal_reconstruction_and_stale_graph () =
  let p1 = Node.create ~id:"p1" ~rack:"r1" () in
  let p2 = Node.create ~id:"p2" ~rack:"r2" () in
  let p3 = Node.create ~id:"p3" ~rack:"r3" () in
  let c = Cluster.bootstrap ~stream:"mem" ~voters:[ p1; p2; p3 ] ~standby:[] in
  ignore (must_ok "lsn1" (Cluster.quorum_append c ~commit_ts_ms:901L ~valid_from_ms:900L ~entity_type:"temp" ~key:"4" "42C"));
  ignore
    (must_ok "lsn2"
       (Cluster.quorum_append c ~commit_ts_ms:902L ~valid_from_ms:902L ~entity_type:"decision" ~key:"9"
          ~refs:[ { edge_kind = "justified_by"; target_type = "temp"; target_key = "4"; target_rev = Some 1L } ]
          "APPROVE"));
  ignore (must_ok "lsn3" (Cluster.quorum_append c ~commit_ts_ms:910L ~valid_from_ms:900L ~entity_type:"temp" ~key:"4" "96C"));

  let segs = Cluster.collect_committed_segments c in
  (* Audit what agent saw at LSN 2 *)
  let as_of_2 = Reconstruct.reconstruct_at_time ~known_at:2L ~valid_at:905L segs in
  (match Reconstruct.find_row as_of_2 ~entity_type:"temp" ~key:"4" with
  | Some r -> check (r.payload = "42C" && r.rev = 1L) "agent view at LSN 2 must be 42C rev 1"
  | None -> failwith "missing temp row at LSN 2");
  check (as_of_2.stale_decisions = []) "no stale decisions at LSN 2";

  (* Present truth at LSN 3 for valid_at 905 must reflect retroactive 96C AND flag stale decision#9 *)
  let as_of_3 = Reconstruct.reconstruct_at_time ~known_at:3L ~valid_at:905L segs in
  (match Reconstruct.find_row as_of_3 ~entity_type:"temp" ~key:"4" with
  | Some r -> check (r.payload = "96C" && r.rev = 2L) "retroactive truth must be 96C rev 2"
  | None -> failwith "missing temp row at LSN 3");
  check (List.length as_of_3.stale_decisions = 1) "decision#9 must be flagged stale after retroactive fix";
  Printf.printf "  [PASS] bitemporal time-t relational reconstruction & causal stale-decision detection\n"

let test_gray_failure_crash_fence_and_repair () =
  let p1 = Node.create ~id:"p1" ~rack:"r1" ~base_fsync_ms:1 () in
  let p2 = Node.create ~id:"p2" ~rack:"r2" ~base_fsync_ms:1 () in
  let p3 = Node.create ~id:"p3" ~rack:"r3" ~base_fsync_ms:2 () in
  let p4 = Node.create ~id:"p4" ~rack:"r2" ~free_pct:98 ~base_fsync_ms:1 () in
  let c = Cluster.bootstrap ~stream:"mem" ~voters:[ p1; p2; p3 ] ~standby:[ p4 ] in

  (* Gray failure: p2 stalls 250ms, Qa=2 must still commit in 2ms *)
  Node.set_fault p2 (Node.Slow_fsync 250);
  let r1 = must_ok "gray" (Cluster.quorum_append c ~commit_ts_ms:100L ~valid_from_ms:100L ~entity_type:"k" ~key:"a" "v1") in
  check (r1.effective_latency_ms = 2) "Qa=2 must hide 250ms gray failure on p2";

  (* Crash p2: writes must keep succeeding on p1 + p3 *)
  Node.set_fault p2 Node.Crashed;
  let r2 = must_ok "crash" (Cluster.quorum_append c ~commit_ts_ms:200L ~valid_from_ms:200L ~entity_type:"k" ~key:"a" "v2") in
  check (r2.lsn = 2L && List.length r2.acked_nodes = 2) "post-crash Qa=2 append must succeed";

  (* Fence, seal, and roll ensemble to include p4 *)
  let tr1, new_seg, new_ens = must_ok "roll" (Cluster.fence_seal_and_roll c) in
  check (new_seg = 2L) "must advance to segment 2";
  check (List.mem "p4" new_ens) "hungry standby p4 must join new ensemble";

  (* Paused zombie from epoch 1 must be blocked *)
  (match Cluster.attempt_zombie_append c ~seg_id:1L ~stale_epoch:1L ~lsn:3L ~entity_type:"k" ~key:"a" "zombie" with
  | Ok _ -> failwith "zombie writer should have been fenced"
  | Error _ -> ());

  (* Write into seg#2 with valid_from=5000, seal seg#2, verify time-t pruning at valid_at=250 *)
  ignore (must_ok "seg2_w" (Cluster.quorum_append c ~commit_ts_ms:5000L ~valid_from_ms:5000L ~entity_type:"k" ~key:"a" "v3"));
  ignore (must_ok "seal2" (Cluster.fence_seal_and_roll c));

  (* Autonomous FetchSegment repair onto p4 *)
  let rep_tr, _ = must_ok "repair" (Cluster.autonomous_repair c ~target:p4 ~seg_id:1L) in
  check (rep_tr.digest_hex = tr1.digest_hex) "repaired segment digest must match sealed trailer";
  let hist = must_ok "history" (Node.history_walk p4 ~entity_type:"k" ~key:"a" ~limit:5) in
  check (List.length hist = 3) "O(k) cross-segment history walk on repaired p4 should return all 3 revisions (seg#2 -> seg#1)" ;

  let pruned = Reconstruct.reconstruct_at_time ~known_at:3L ~valid_at:250L (Cluster.collect_committed_segments c) in
  check (pruned.segments_pruned >= 1) "seg#2 (min_valid=5000) must be pruned when reconstructing valid_at=250";
  (match Reconstruct.find_row pruned ~entity_type:"k" ~key:"a" with
  | Some r -> check (r.payload = "v2") "time-t reconstruction at valid_at=250 must yield v2"
  | None -> failwith "expected row k:a at valid_at=250");
  Printf.printf "  [PASS] gray-failure Qa=2 immunity, crash survival, zombie fence, digest repair & bitemporal pruning\n"

let () =
  Printf.printf "Running Recollect v0.00001 deterministic verification suite:\n";
  test_crc_and_tamper_detection ();
  test_bitemporal_reconstruction_and_stale_graph ();
  test_gray_failure_crash_fence_and_repair ();
  Printf.printf "All Recollect tests passed.\n"
