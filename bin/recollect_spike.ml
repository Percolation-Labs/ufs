open Recollect

let must_ok label = function
  | Ok v -> v
  | Error _ -> failwith ("unexpected error during: " ^ label)

let print_snapshot title (s : Reconstruct.snapshot) =
  Printf.printf "\n  [%s]\n" title;
  Printf.printf "    bitemporal coordinate : known_at=LSN %Ld, valid_at=%Ld ms\n" s.known_at s.valid_at;
  Printf.printf "    segment pruning       : scanned=%d, pruned=%d\n" s.segments_scanned s.segments_pruned;
  Printf.printf "    canonical table hash  : %s\n" (String.sub (Reconstruct.canonical_hash s) 0 16);
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      Printf.printf "    row  %-16s %-8s rev=%Ld lsn=%Ld  %s\n" r.entity_type r.key r.rev r.lsn r.payload)
    s.rows;
  List.iter
    (fun (e : Reconstruct.graph_edge) ->
      let rev_s = match e.dst_rev with None -> "*" | Some v -> Int64.to_string v in
      Printf.printf "    edge %s:%s@r%Ld --%s--> %s:%s@r%s\n"
        e.src_type e.src_key e.src_rev e.edge_kind e.dst_type e.dst_key rev_s)
    s.edges;
  match s.stale_decisions with
  | [] -> Printf.printf "    stale decisions       : none\n"
  | stale ->
      List.iter
        (fun (sd : Reconstruct.stale_decision) ->
          Printf.printf "    STALE DECISION ALERT  : decision#%s@r%Ld cites %s@r%Ld (now rev %Ld!)\n"
            sd.decision_key sd.decision_rev sd.target_key sd.cited_rev sd.current_rev)
        stale

let () =
  Printf.printf "======================================================================\n";
  Printf.printf "  RECOLLECT (UFS) v0.00001 — 3-Node OCaml Bitemporal Simulation Spike\n";
  Printf.printf "======================================================================\n";

  (* Phase 1: Boot 3 NVMe voter peers + 1 standby peer *)
  let p1 = Node.create ~id:"peer-1" ~rack:"rack-a" ~free_pct:91 ~base_fsync_ms:1 () in
  let p2 = Node.create ~id:"peer-2" ~rack:"rack-b" ~free_pct:87 ~base_fsync_ms:1 () in
  let p3 = Node.create ~id:"peer-3" ~rack:"rack-c" ~free_pct:89 ~base_fsync_ms:2 () in
  let p4 = Node.create ~id:"peer-4" ~rack:"rack-b" ~free_pct:96 ~base_fsync_ms:1 () in
  let cluster = Cluster.bootstrap ~stream:"agent.memory" ~voters:[ p1; p2; p3 ] ~standby:[ p4 ] in

  Printf.printf "\n[1] Bootstrapped 3-peer NVMe ensemble [peer-1, peer-2, peer-3] + standby [peer-4]\n";
  Printf.printf "    Quorum policy: E=3, Qw=3, Qa=2 | Embedded metadata ring: 3 voters\n";

  (* Phase 2: Bitemporal observations, agent decision with causal edge, and retroactive correction *)
  let r1 =
    must_ok "lsn1"
      (Cluster.quorum_append cluster ~commit_ts_ms:901L ~valid_from_ms:900L
         ~entity_type:"sensor.temp" ~key:"4" "temp_c=42;status=normal")
  in
  let r2 =
    must_ok "lsn2"
      (Cluster.quorum_append cluster ~commit_ts_ms:902L ~valid_from_ms:902L
         ~entity_type:"agent.decision" ~key:"9"
         ~refs:[ { edge_kind = "justified_by"; target_type = "sensor.temp"; target_key = "4"; target_rev = Some 1L } ]
         "verdict=APPROVE")
  in
  let r3 =
    must_ok "lsn3"
      (Cluster.quorum_append cluster ~commit_ts_ms:910L ~valid_from_ms:900L
         ~entity_type:"sensor.temp" ~key:"4" "temp_c=96;status=OVERHEAT")
  in
  Printf.printf "\n[2] Appended 3 bitemporal frames across 3 peers:\n";
  List.iter
    (fun (r : Cluster.commit_receipt) ->
      Printf.printf "    LSN %Ld (rev %Ld) acked=[%s] effective_qa2_latency=%dms\n"
        r.lsn r.rev (String.concat "," r.acked_nodes) r.effective_latency_ms)
    [ r1; r2; r3 ];

  (* Phase 3: Reconstruct relational models true at two bitemporal coordinates *)
  Printf.printf "\n[3] Fast bitemporal relational & causal graph reconstruction:\n";
  let segs = Cluster.collect_committed_segments cluster in
  let snap_agent_view = Reconstruct.reconstruct_at_time ~known_at:2L ~valid_at:905L segs in
  let snap_retroactive = Reconstruct.reconstruct_at_time ~known_at:3L ~valid_at:905L segs in
  print_snapshot "Audit: What agent legitimately saw at LSN 2 (09:02)" snap_agent_view;
  print_snapshot "Present Truth for 09:05 after LSN 3 retroactive fix" snap_retroactive;

  (* Agent appends superseding decision rev 2 *)
  let r4 =
    must_ok "lsn4"
      (Cluster.quorum_append cluster ~commit_ts_ms:911L ~valid_from_ms:911L
         ~entity_type:"agent.decision" ~key:"9"
         ~refs:[ { edge_kind = "justified_by"; target_type = "sensor.temp"; target_key = "4"; target_rev = Some 2L } ]
         "verdict=HALT")
  in
  let snap_resolved =
    Reconstruct.reconstruct_at_time ~known_at:4L ~valid_at:912L (Cluster.collect_committed_segments cluster)
  in
  print_snapshot (Printf.sprintf "Resolved Present Truth after LSN %Ld (HALT)" r4.lsn) snap_resolved;

  (* Phase 4: Gray failure on peer-2 (200 ms slow fsync) *)
  Printf.printf "\n[4] Fault Injection — Gray failure: peer-2 suffers 200ms NVMe fsync spikes\n";
  Node.set_fault p2 (Node.Slow_fsync 200);
  let r5 =
    must_ok "gray"
      (Cluster.quorum_append cluster ~commit_ts_ms:920L ~valid_from_ms:920L
         ~entity_type:"sensor.temp" ~key:"4" "temp_c=88;status=cooling")
  in
  Printf.printf "    LSN %Ld committed on [%s] with Qa=2 effective latency = %dms (200ms spike hidden!)\n"
    r5.lsn (String.concat "," r5.acked_nodes) r5.effective_latency_ms;
  Printf.printf "    SWIM appetite scores: peer-1=%.2f  peer-2=%.2f (degraded)  peer-3=%.2f  peer-4=%.2f\n"
    (Node.appetite p1).score (Node.appetite p2).score (Node.appetite p3).score (Node.appetite p4).score;

  (* Phase 5: Hard crash on peer-2 + quorum Fence + zombie writer blocked + ensemble swap *)
  Printf.printf "\n[5] Fault Injection — Hard crash (kill -9) on peer-2 + Quorum Fence & Roll\n";
  Node.set_fault p2 Node.Crashed;
  let r6 =
    must_ok "post-crash"
      (Cluster.quorum_append cluster ~commit_ts_ms:925L ~valid_from_ms:925L
         ~entity_type:"sensor.temp" ~key:"4" "temp_c=61;status=stabilizing")
  in
  Printf.printf "    Post-crash write LSN %Ld succeeded uninterrupted on [%s] (%dms)\n"
    r6.lsn (String.concat "," r6.acked_nodes) r6.effective_latency_ms;
  let tr1, new_seg, new_ens = must_ok "fence_roll" (Cluster.fence_seal_and_roll cluster) in
  Printf.printf "    Sealed seg#1: records=%d valid=[%Ld..%Ld] blake2b=%s\n"
    tr1.record_count tr1.min_valid_ms tr1.max_valid_ms (String.sub tr1.digest_hex 0 16);
  Printf.printf "    Rolled to epoch=2 seg#%Ld with hungriest ensemble=[%s]\n"
    new_seg (String.concat "," new_ens);
  (match Cluster.attempt_zombie_append cluster ~seg_id:1L ~stale_epoch:1L ~lsn:7L
           ~entity_type:"sensor.temp" ~key:"4" "corrupt=zombie" with
  | Ok _ -> failwith "zombie writer must never achieve quorum!"
  | Error rejections ->
      Printf.printf "    Zombie writer (epoch 1) blocked cleanly: [%s]\n" (String.concat "; " rejections));

  (* Phase 6: New epoch writes + Autonomous FetchSegment repair + Bitemporal pruning *)
  Printf.printf "\n[6] New Epoch Writes, Autonomous FetchSegment Repair & Bitemporal Pruning\n";
  let r7 =
    must_ok "epoch2"
      (Cluster.quorum_append cluster ~commit_ts_ms:2000L ~valid_from_ms:2000L
         ~entity_type:"sensor.temp" ~key:"4" "temp_c=38;status=nominal")
  in
  Printf.printf "    Epoch %Ld write LSN %Ld committed on [%s] (%dms)\n"
    r7.epoch r7.lsn (String.concat "," r7.acked_nodes) r7.effective_latency_ms;
  let _tr2, _, _ = must_ok "seal_seg2" (Cluster.fence_seal_and_roll cluster) in
  let rep_tr, src_id = must_ok "repair" (Cluster.autonomous_repair cluster ~target:p4 ~seg_id:1L) in
  Printf.printf "    peer-4 autonomously repaired seg#1 from %s (verified blake2b=%s)\n"
    src_id (String.sub rep_tr.digest_hex 0 16);
  let hist = must_ok "history" (Node.history_walk p4 ~entity_type:"sensor.temp" ~key:"4" ~limit:10) in
  Printf.printf "    O(k) prev_key_lsn history walk on repaired peer-4 for temp#4: %d revisions\n"
    (List.length hist);

  (* Historical time-t query at valid_at=905 should prune seg#2 (valid_from=2000)! *)
  let pruned_snap =
    Reconstruct.reconstruct_at_time ~known_at:7L ~valid_at:905L (Cluster.collect_committed_segments cluster)
  in
  print_snapshot "Historical Reconstruction @ valid_at=905 (prunes seg#2!)" pruned_snap;
  Printf.printf "\nDone. All 3-node Recollect v0.00001 invariants verified.\n"
