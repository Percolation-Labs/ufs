open Recollect

let check cond msg =
  if not cond then failwith ("ASSERTION FAILED: " ^ msg)

let must_ok msg = function
  | Ok v -> v
  | Error _ -> failwith ("UNEXPECTED ERROR: " ^ msg)

let must_commit msg = function
  | Cluster.Committed r -> r
  | Cluster.Rejected reason ->
      failwith (Printf.sprintf "UNEXPECTED REJECTION (%s): %s" msg reason)
  | Cluster.Unresolved { request_id; lsn; reason } ->
      failwith
        (Printf.sprintf "UNEXPECTED UNRESOLVED (%s, req=%s, lsn=%Ld): %s" msg
           request_id lsn reason)

let must_disk_commit msg = function
  | Disk_store.Committed r -> r
  | Disk_store.Rejected reason ->
      failwith (Printf.sprintf "UNEXPECTED DISK REJECTION (%s): %s" msg reason)
  | Disk_store.Unresolved { request_id; reason } ->
      failwith
        (Printf.sprintf "UNEXPECTED DISK UNRESOLVED (%s, req=%s): %s" msg
           request_id reason)

let rec rm_rf path =
  try
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
        let dh = Unix.opendir path in
        Fun.protect
          ~finally:(fun () -> try Unix.closedir dh with Unix.Unix_error _ -> ())
          (fun () ->
            let rec loop () =
              match Unix.readdir dh with
              | "." | ".." -> loop ()
              | entry ->
                  rm_rf (Filename.concat path entry);
                  loop ()
              | exception End_of_file -> ()
            in
            loop ());
        Unix.rmdir path
    | _ -> Unix.unlink path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let pid = Unix.getpid () in
  let rec attempt i =
    let dir =
      Filename.concat base
        (Printf.sprintf "%s_%d_%d_%d" prefix pid
           (int_of_float (Unix.gettimeofday () *. 1000.0) land 0xFFFFF)
           i)
    in
    try
      Unix.mkdir dir 0o755;
      dir
    with Unix.Unix_error (Unix.EEXIST, _, _) -> attempt (i + 1)
  in
  attempt 0

(* 1. CRC32C chaining, tamper detection, and binary codec round-trip *)
let test_crc_and_binary_codec () =
  let c1 = Crc.crc32c "123456789" in
  check (c1 = 0xe3069283l) "Castagnoli CRC32C check vector must match 0xe3069283";
  let chained = Crc.chain ~prev_crc:0l ~header_crc:c1 ~payload_crc:(Crc.crc32c "abc") in
  let chained2 = Crc.chain ~prev_crc:c1 ~header_crc:c1 ~payload_crc:(Crc.crc32c "abc") in
  check (chained <> chained2) "CRC chain must depend on prev_crc";

  let seg = Segment.create ~id:1L ~stream:"codec.stream" ~epoch:1L in
  let naughty = "\000\n|;:\\" in
  let binary_payload = "\000\001\002\n|;:\\\"'\255payload\000end" in
  let refs =
    [
      {
        Frame.edge_kind = "edge\000|;:";
        target_stream = "s\n:\\";
        target_type = "type|;\\";
        target_key = naughty;
        target_rev = Some 7L;
      };
      {
        Frame.edge_kind = "unpinned";
        target_stream = "codec.stream";
        target_type = "sensor";
        target_key = "k2";
        target_rev = None;
      };
    ]
  in
  let kinds =
    [
      Frame.Live;
      Frame.Tombstone;
      Frame.Retract 1L;
      Frame.Omitted
        {
          size = 4096;
          digest_hex = Crc.blake2b_256_hex [ "cold-blob"; naughty ];
          reason = "evicted\000|;:\\cold";
        };
    ]
  in
  let prev_crc = ref 0l in
  List.iteri
    (fun idx kind ->
      let lsn = Int64.of_int (idx + 1) in
      let rev = Int64.of_int (idx + 1) in
      let valid_to_ms = if idx mod 2 = 0 then None else Some 9999L in
      let prev_key_lsn = if idx = 0 then None else Some (Int64.of_int idx) in
      let payload = if kind = Frame.Live then binary_payload else naughty in
      let f =
        Frame.make ~lineage:"lin\000|;:\\" ~stream:"codec.stream" ~epoch:1L ~lsn
          ~request_id:("req-" ^ naughty ^ string_of_int idx)
          ~prev_key_lsn ~rev ~commit_ts_ms:(100L) ~valid_from_ms:50L ?valid_to_ms
          ~entity_type:("ent" ^ naughty) ~key:("key" ^ naughty) ~kind ~refs
          ~prev_frame_crc:!prev_crc payload
      in
      check (Frame.verify ~expected_prev_crc:!prev_crc f) "fresh frame must verify";
      let wire = Frame.encode_record f in
      let decoded = must_ok "decode_record" (Frame.decode_record wire) in
      check (decoded = f) "decoded frame must equal original frame bit-for-bit";
      check (Frame.verify ~expected_prev_crc:!prev_crc decoded)
        "decoded frame must verify against expected_prev_crc";
      check (not (Frame.verify ~expected_prev_crc:(Int32.logxor !prev_crc 1l) decoded))
        "wrong prev_crc must fail verification";
      (* Truncated wire must fail decode *)
      let truncated = String.sub wire 0 (String.length wire - 3) in
      (match Frame.decode_record truncated with
      | Error _ -> ()
      | Ok _ -> failwith "truncated record must fail decode_record");
      ignore (must_ok "segment append" (Segment.append seg f));
      prev_crc := f.chain_crc)
    kinds;

  (* Tamper detection on segment append *)
  let last_frame = List.hd (List.rev (Segment.frames seg)) in
  let tampered =
    { last_frame with lsn = 5L; prev_frame_crc = !prev_crc; payload = "tampered!" }
  in
  (match Segment.append seg tampered with
  | Error (Segment.Corrupt_crc 5L) -> ()
  | _ -> failwith "expected Corrupt_crc on tampered payload");
  check (Segment.verify_chain seg) "valid segment chain must verify";
  Printf.printf "  [PASS] crc32c chaining, tamper detection & binary codec round-trip\n"

(* 2. UFS-COMMIT-1 regression: partial write commit visibility & automatic fence/roll *)
let test_partial_write_commit_visibility () =
  let stream = "ufs.commit" in
  let p1 = Node.create ~id:"p1" ~rack:"r1" () in
  let p2 = Node.create ~id:"p2" ~rack:"r2" () in
  let p3 = Node.create ~id:"p3" ~rack:"r3" () in
  let c = Cluster.bootstrap ~stream ~voters:[ p1; p2; p3 ] ~standby:[] () in

  (* 1. Commit v1 at LSN 1 across 3 peers *)
  let r1 =
    must_commit "commit v1"
      (Cluster.quorum_append c ~request_id:"req-v1" ~commit_ts_ms:100L
         ~valid_from_ms:100L ~entity_type:"cfg" ~key:"alpha" "v1")
  in
  check (r1.lsn = 1L && r1.rev = 1L) "v1 must commit at LSN 1 rev 1";
  check (Cluster.committed_frontier c = 1L) "committed frontier must be 1";

  (* 2. Crash 2 peers (p2, p3). Append failed-v2 -> MUST return Unresolved *)
  Node.set_fault p2 Node.Crashed;
  Node.set_fault p3 Node.Crashed;
  (match
     Cluster.quorum_append c ~request_id:"req-fail-v2" ~commit_ts_ms:200L
       ~valid_from_ms:200L ~entity_type:"cfg" ~key:"alpha" "failed-v2"
   with
  | Cluster.Unresolved { request_id; lsn; _ } ->
      check (request_id = "req-fail-v2") "unresolved request_id must match";
      check (lsn = 2L) "partial write LSN must be 2"
  | Cluster.Committed _ ->
      failwith "UFS-COMMIT-1 violation: partial write MUST NOT return Committed!"
  | Cluster.Rejected msg ->
      failwith ("expected Unresolved on 1/3 partial write, got Rejected: " ^ msg));
  check (Cluster.committed_frontier c = 1L) "frontier must not advance on partial write";
  check (Cluster.is_tainted c) "open segment must be marked tainted after partial write";

  (* 3. Node.rpc_get_key on p1 MUST still return v1 (NOT None and NOT failed-v2) *)
  (match must_ok "p1 get_key" (Node.rpc_get_key ~stream ~entity_type:"cfg" ~key:"alpha" p1) with
  | Some f ->
      check (f.payload = "v1" && f.lsn = 1L && f.rev = 1L)
        "p1 rpc_get_key must still return committed v1 (not failed-v2)"
  | None -> failwith "p1 rpc_get_key must not return None after partial write");

  (* 4. Reconstruct.reconstruct_segments MUST exclude failed-v2 *)
  let snap_cluster =
    Reconstruct.reconstruct_segments
      ~committed_frontier:(Cluster.committed_frontier c) ~known_at:10L ~valid_at:500L
      (Cluster.collect_committed_segments c)
  in
  (match Reconstruct.find_row ~stream ~entity_type:"cfg" ~key:"alpha" snap_cluster with
  | Some r ->
      check (r.payload = "v1" && r.lsn = 1L)
        "reconstruct_segments(cluster) must exclude failed-v2 and return v1"
  | None -> failwith "missing cfg:alpha in cluster reconstruction");
  let snap_raw_p1 =
    Reconstruct.reconstruct_segments
      ~committed_frontier:(Cluster.committed_frontier c) ~known_at:10L ~valid_at:500L
      (Node.all_segments p1)
  in
  (match Reconstruct.find_row ~stream ~entity_type:"cfg" ~key:"alpha" snap_raw_p1 with
  | Some r ->
      check (r.payload = "v1" && r.lsn = 1L)
        "reconstruct_segments(raw p1 segments) must clamp to committed_frontier"
  | None -> failwith "missing cfg:alpha in raw p1 reconstruction");

  (* 5. Restore p2, p3 and append accepted-v2 -> automatic fence/roll, zero conflicting LSNs *)
  Node.set_fault p2 Node.Healthy;
  Node.set_fault p3 Node.Healthy;
  let r_ok =
    must_commit "accepted-v2"
      (Cluster.quorum_append c ~request_id:"req-ok-v2" ~commit_ts_ms:300L
         ~valid_from_ms:300L ~entity_type:"cfg" ~key:"alpha" "accepted-v2")
  in
  check (r_ok.epoch = 2L && r_ok.segment_id = 2L)
    "tainted segment must automatically fence and roll to epoch 2 seg 2";
  check (r_ok.lsn > 2L && r_ok.rev = 2L)
    "accepted-v2 must retire partial LSN 2 and commit at rev 2";
  check (not (Cluster.is_tainted c)) "cluster must be untainted after roll";

  (* Verify NO peer contains failed-v2 and NO conflicting payloads exist at any LSN *)
  let lsn_payloads : (int64, string) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun peer ->
      (match must_ok "peer get_key" (Node.rpc_get_key ~stream ~entity_type:"cfg" ~key:"alpha" peer) with
      | Some f ->
          check (f.payload = "accepted-v2" && f.lsn = r_ok.lsn && f.rev = 2L)
            ("peer " ^ Node.id peer ^ " must serve accepted-v2")
      | None -> failwith ("peer " ^ Node.id peer ^ " missing accepted-v2"));
      List.iter
        (fun seg ->
          List.iter
            (fun (f : Frame.t) ->
              check (f.payload <> "failed-v2")
                ("failed-v2 leaked onto peer " ^ Node.id peer);
              match Hashtbl.find_opt lsn_payloads f.lsn with
              | None -> Hashtbl.replace lsn_payloads f.lsn f.payload
              | Some existing ->
                  check (existing = f.payload)
                    (Printf.sprintf "conflicting payloads at LSN %Ld across peers" f.lsn))
            (Segment.frames seg))
        (Node.all_segments peer))
    [ p1; p2; p3 ];

  (* 6. Retry req-ok-v2 identically -> exact same lsn/rev; mutated -> Rejected *)
  let r_dup =
    must_commit "retry identical req-ok-v2"
      (Cluster.quorum_append c ~request_id:"req-ok-v2" ~commit_ts_ms:300L
         ~valid_from_ms:300L ~entity_type:"cfg" ~key:"alpha" "accepted-v2")
  in
  check (r_dup.lsn = r_ok.lsn && r_dup.rev = r_ok.rev)
    "identical retry must return exact same lsn and rev";
  (match
     Cluster.quorum_append c ~request_id:"req-ok-v2" ~commit_ts_ms:300L
       ~valid_from_ms:300L ~entity_type:"cfg" ~key:"alpha" "mutated-v2"
   with
  | Cluster.Rejected _ -> ()
  | Cluster.Committed _ -> failwith "mutated retry MUST be Rejected, not Committed"
  | Cluster.Unresolved _ -> failwith "mutated retry MUST be Rejected, not Unresolved");

  Printf.printf "  [PASS] UFS-COMMIT-1 partial-write visibility, fence/roll & retry idempotency\n"

(* 3. UFS-TIME-1: half-open intervals, partial corrections, bounded tombstones, retractions, order independence *)
let test_temporal_intervals_tombstones_retractions () =
  let stream = "ufs.time" in
  let f1 =
    Frame.make ~lineage:"lin-t" ~stream ~epoch:1L ~lsn:1L ~prev_key_lsn:None ~rev:1L
      ~commit_ts_ms:901L ~valid_from_ms:900L ~entity_type:"sensor.temp" ~key:"4"
      ~prev_frame_crc:0l "42C"
  in
  let f2 =
    Frame.make ~lineage:"lin-t" ~stream ~epoch:1L ~lsn:2L ~prev_key_lsn:(Some 1L) ~rev:2L
      ~commit_ts_ms:910L ~valid_from_ms:905L ~valid_to_ms:910L
      ~entity_type:"sensor.temp" ~key:"4" ~prev_frame_crc:f1.chain_crc "96C"
  in
  let expect_payload frames ?retraction_policy ~known_at ~valid_at expected msg =
    let snap =
      Reconstruct.reconstruct_at_time ?retraction_policy ~known_at ~valid_at frames
    in
    let actual =
      match Reconstruct.find_row ~stream ~entity_type:"sensor.temp" ~key:"4" snap with
      | None -> None
      | Some r -> Some r.payload
    in
    check (actual = expected) msg
  in

  (* Half-open [900, inf)=42C + partial correction [905, 910)=96C *)
  let base_frames = [ f1; f2 ] in
  expect_payload base_frames ~known_at:2L ~valid_at:899L None "before 900 must be None";
  expect_payload base_frames ~known_at:2L ~valid_at:902L (Some "42C") "t=902 must be 42C";
  expect_payload base_frames ~known_at:2L ~valid_at:905L (Some "96C") "t=905 (inclusive) must be 96C";
  expect_payload base_frames ~known_at:2L ~valid_at:907L (Some "96C") "t=907 must be 96C";
  expect_payload base_frames ~known_at:2L ~valid_at:910L (Some "42C") "t=910 (exclusive) must return to 42C";
  expect_payload base_frames ~known_at:2L ~valid_at:912L (Some "42C") "t=912 must be 42C";

  (* Bounded tombstone [905, 910) suppresses 907 while keeping 902 and 912 alive *)
  let f3_tomb =
    Frame.make ~lineage:"lin-t" ~stream ~epoch:1L ~lsn:3L ~prev_key_lsn:(Some 2L) ~rev:3L
      ~commit_ts_ms:920L ~valid_from_ms:905L ~valid_to_ms:910L
      ~entity_type:"sensor.temp" ~key:"4" ~kind:Frame.Tombstone
      ~prev_frame_crc:f2.chain_crc ""
  in
  let tomb_frames = [ f1; f2; f3_tomb ] in
  expect_payload tomb_frames ~known_at:3L ~valid_at:902L (Some "42C")
    "t=902 must remain alive outside bounded tombstone";
  expect_payload tomb_frames ~known_at:3L ~valid_at:907L None
    "t=907 must be suppressed by bounded tombstone [905,910)";
  expect_payload tomb_frames ~known_at:3L ~valid_at:912L (Some "42C")
    "t=912 must remain alive outside bounded tombstone";

  (* Explicit Frame.Retract under BOTH Reappear_earlier and Suppress *)
  let f3_retract =
    Frame.make ~lineage:"lin-t" ~stream ~epoch:1L ~lsn:3L ~prev_key_lsn:(Some 2L) ~rev:3L
      ~commit_ts_ms:925L ~valid_from_ms:900L ~entity_type:"sensor.temp" ~key:"4"
      ~kind:(Frame.Retract 2L) ~prev_frame_crc:f2.chain_crc ""
  in
  let retract_frames = [ f1; f2; f3_retract ] in
  expect_payload retract_frames ~retraction_policy:Reconstruct.Reappear_earlier
    ~known_at:3L ~valid_at:907L (Some "42C")
    "Retract under Reappear_earlier must reveal earlier 42C at t=907";
  expect_payload retract_frames ~retraction_policy:Reconstruct.Suppress
    ~known_at:3L ~valid_at:907L None
    "Retract under Suppress must hide key at t=907";
  expect_payload retract_frames ~retraction_policy:Reconstruct.Suppress
    ~known_at:3L ~valid_at:902L (Some "42C")
    "Retract of [905,910) under Suppress must not hide unaffected t=902";

  (* Segment-order independence: reversing segment list yields bit-identical canonical_hash *)
  let seg1 = Segment.create ~id:1L ~stream ~epoch:1L in
  ignore (must_ok "seg1 append" (Segment.append seg1 f1));
  ignore (must_ok "seg1 seal" (Segment.seal_up_to seg1 ~epoch:1L ~committed_lsn:1L));
  let seg2 = Segment.create ~id:2L ~stream ~epoch:2L in
  let f2_s2 =
    Frame.make ~lineage:"lin-t" ~stream ~epoch:2L ~lsn:2L ~prev_key_lsn:(Some 1L) ~rev:2L
      ~commit_ts_ms:910L ~valid_from_ms:905L ~valid_to_ms:910L
      ~entity_type:"sensor.temp" ~key:"4" ~prev_frame_crc:0l "96C"
  in
  ignore (must_ok "seg2 append" (Segment.append seg2 f2_s2));
  ignore (must_ok "seg2 seal" (Segment.seal_up_to seg2 ~epoch:2L ~committed_lsn:2L));
  let snap_fwd =
    Reconstruct.reconstruct_segments ~committed_frontier:2L ~known_at:2L ~valid_at:907L
      [ seg1; seg2 ]
  in
  let snap_rev =
    Reconstruct.reconstruct_segments ~committed_frontier:2L ~known_at:2L ~valid_at:907L
      [ seg2; seg1 ]
  in
  check (Reconstruct.canonical_hash snap_fwd = Reconstruct.canonical_hash snap_rev)
    "reversing segment list must produce bit-identical canonical_hash";

  Printf.printf "  [PASS] UFS-TIME-1 intervals, bounded tombstones, retractions & order independence\n"

(* 4. UFS-EVIDENCE-1: neutral evidence observations, Ufd_policy separation, and cyclic graph termination *)
let test_evidence_observations_cyclic_graph_and_ufd_policy () =
  let stream = "ufs.ev" in
  let p1 = Node.create ~id:"p1" ~rack:"r1" () in
  let p2 = Node.create ~id:"p2" ~rack:"r2" () in
  let p3 = Node.create ~id:"p3" ~rack:"r3" () in
  let c = Cluster.bootstrap ~stream ~voters:[ p1; p2; p3 ] ~standby:[] () in

  ignore
    (must_commit "temp r1"
       (Cluster.quorum_append c ~request_id:"ev-1" ~commit_ts_ms:901L ~valid_from_ms:900L
          ~entity_type:"sensor.temp" ~key:"4" "42C"));
  ignore
    (must_commit "decision r1"
       (Cluster.quorum_append c ~request_id:"ev-2" ~commit_ts_ms:902L ~valid_from_ms:902L
          ~entity_type:"agent.decision" ~key:"9"
          ~refs:
            [
              {
                Frame.edge_kind = "justified_by";
                target_stream = stream;
                target_type = "sensor.temp";
                target_key = "4";
                target_rev = Some 1L;
              };
            ]
          "APPROVE"));
  ignore
    (must_commit "temp r2"
       (Cluster.quorum_append c ~request_id:"ev-3" ~commit_ts_ms:910L ~valid_from_ms:900L
          ~entity_type:"sensor.temp" ~key:"4" "96C"));

  let segs = Cluster.collect_committed_segments c in
  let frontier = Cluster.committed_frontier c in

  (* At known_at=2: no observations *)
  let snap2 =
    Reconstruct.reconstruct_segments ~committed_frontier:frontier ~known_at:2L ~valid_at:905L segs
  in
  check (snap2.evidence_observations = []) "no evidence observations at LSN 2";

  (* At known_at=3: decision#9 remains present (not auto-invalidated) + neutral Changed observation *)
  let snap3 =
    Reconstruct.reconstruct_segments ~committed_frontier:frontier ~known_at:3L ~valid_at:905L segs
  in
  (match Reconstruct.find_row ~stream ~entity_type:"agent.decision" ~key:"9" snap3 with
  | Some r ->
      check (r.payload = "APPROVE")
        "neutral projector must keep decision#9 intact without auto-invalidating"
  | None -> failwith "decision#9 must remain present in snapshot");
  (match snap3.evidence_observations with
  | [ obs ] ->
      check (obs.decision_key = "9" && obs.target_key = "4")
        "observation must link decision#9 -> temp#4";
      (match obs.status with
      | Reconstruct.Changed { cited_rev = 1L; current_rev = 2L } -> ()
      | _ -> failwith "expected Changed { cited_rev = 1; current_rev = 2 }")
  | _ -> failwith "expected exactly one neutral evidence observation");

  (* Ufd_policy: strict_reconsider vs retain_on_minor_change *)
  let strict_eval =
    Reconstruct.Ufd_policy.evaluate
      ~policy:Reconstruct.Ufd_policy.strict_reconsider snap3.evidence_observations
  in
  (match strict_eval with
  | [ (_, Reconstruct.Ufd_policy.Reconsider _) ] -> ()
  | _ -> failwith "strict_reconsider must yield Reconsider on Changed");

  let lenient_eval =
    Reconstruct.Ufd_policy.evaluate
      ~policy:Reconstruct.Ufd_policy.retain_on_minor_change snap3.evidence_observations
  in
  (match lenient_eval with
  | [ (_, Reconstruct.Ufd_policy.Retain _) ] -> ()
  | _ -> failwith "retain_on_minor_change must yield Retain for delta=1 change");

  (* Retracted evidence under strict_reconsider must yield Supersede *)
  ignore
    (must_commit "retract temp r1"
       (Cluster.quorum_append c ~request_id:"ev-4" ~commit_ts_ms:915L ~valid_from_ms:900L
          ~entity_type:"sensor.temp" ~key:"4" ~kind:(Frame.Retract 1L) ""));
  let snap4 =
    Reconstruct.reconstruct_segments
      ~committed_frontier:(Cluster.committed_frontier c) ~known_at:4L ~valid_at:905L
      (Cluster.collect_committed_segments c)
  in
  (match
     Reconstruct.Ufd_policy.evaluate
       ~policy:Reconstruct.Ufd_policy.strict_reconsider snap4.evidence_observations
   with
  | [ (obs, Reconstruct.Ufd_policy.Supersede _) ] ->
      check (obs.status = Reconstruct.Retracted { cited_lsn = 1L })
        "retracted cited LSN 1 must produce Retracted observation"
  | _ -> failwith "strict_reconsider must yield Supersede when cited evidence is Retracted");

  (* Cyclic graph A -> B -> A must terminate cleanly in reachable_subgraph *)
  let gs = "ufs.cycle" in
  let fa =
    Frame.make ~lineage:"lin-g" ~stream:gs ~epoch:1L ~lsn:1L ~prev_key_lsn:None ~rev:1L
      ~commit_ts_ms:10L ~valid_from_ms:10L ~entity_type:"node" ~key:"A"
      ~refs:
        [
          {
            Frame.edge_kind = "links";
            target_stream = gs;
            target_type = "node";
            target_key = "B";
            target_rev = Some 1L;
          };
        ]
      ~prev_frame_crc:0l "A"
  in
  let fb =
    Frame.make ~lineage:"lin-g" ~stream:gs ~epoch:1L ~lsn:2L ~prev_key_lsn:None ~rev:1L
      ~commit_ts_ms:11L ~valid_from_ms:10L ~entity_type:"node" ~key:"B"
      ~refs:
        [
          {
            Frame.edge_kind = "links";
            target_stream = gs;
            target_type = "node";
            target_key = "A";
            target_rev = Some 1L;
          };
        ]
      ~prev_frame_crc:fa.chain_crc "B"
  in
  let gsnap = Reconstruct.reconstruct_at_time ~known_at:2L ~valid_at:20L [ fa; fb ] in
  let edges =
    Reconstruct.reachable_subgraph gsnap ~start_type:"node" ~start_key:"A" ~max_depth:10
  in
  check (List.length edges = 2) "cyclic A -> B -> A reachable_subgraph must terminate with 2 edges";
  Printf.printf "  [PASS] UFS-EVIDENCE-1 neutral observations, Ufd_policy & cyclic graph termination\n"

(* 5. UFS-DURABLE-1 model: gray failure, crash, fence/roll, repair & conservative bitemporal pruning *)
let test_gray_failure_crash_fence_and_repair () =
  let stream = "mem" in
  let p1 = Node.create ~id:"p1" ~rack:"r1" ~base_fsync_ms:1 () in
  let p2 = Node.create ~id:"p2" ~rack:"r2" ~base_fsync_ms:1 () in
  let p3 = Node.create ~id:"p3" ~rack:"r3" ~base_fsync_ms:2 () in
  let p4 = Node.create ~id:"p4" ~rack:"r2" ~free_pct:98 ~base_fsync_ms:1 () in
  let c = Cluster.bootstrap ~stream ~voters:[ p1; p2; p3 ] ~standby:[ p4 ] () in

  (* Gray failure: p2 stalls 250ms, Qa=2 must still commit in 2ms *)
  Node.set_fault p2 (Node.Slow_fsync 250);
  let r1 =
    must_commit "gray"
      (Cluster.quorum_append c ~commit_ts_ms:100L ~valid_from_ms:100L
         ~entity_type:"k" ~key:"a" "v1")
  in
  check (r1.effective_latency_ms = 2) "Qa=2 must hide 250ms gray failure on p2";

  (* Crash p2: writes must keep succeeding on p1 + p3 *)
  Node.set_fault p2 Node.Crashed;
  let r2 =
    must_commit "crash"
      (Cluster.quorum_append c ~commit_ts_ms:200L ~valid_from_ms:200L
         ~entity_type:"k" ~key:"a" "v2")
  in
  check (r2.lsn = 2L && List.length r2.acked_nodes = 2) "post-crash Qa=2 append must succeed";

  (* Fence, seal, and roll ensemble to include p4 *)
  let tr1, new_seg, new_ens = must_ok "roll" (Cluster.fence_seal_and_roll c) in
  check (new_seg = 2L) "must advance to segment 2";
  check (List.mem "p4" new_ens) "hungry standby p4 must join new ensemble";
  check tr1.has_open_ended "seg#1 with open-ended frames must set has_open_ended = true";
  check (tr1.max_valid_to_ms = None) "open-ended seg#1 must have max_valid_to_ms = None";

  (* Paused zombie from epoch 1 must be blocked *)
  (match
     Cluster.attempt_zombie_append c ~seg_id:1L ~stale_epoch:1L ~lsn:3L
       ~entity_type:"k" ~key:"a" "zombie"
   with
  | Ok _ -> failwith "zombie writer should have been fenced"
  | Error _ -> ());

  (* Write bounded interval [5000, 6000) into seg#2, seal seg#2 *)
  ignore
    (must_commit "seg2_w"
       (Cluster.quorum_append c ~commit_ts_ms:5000L ~valid_from_ms:5000L
          ~valid_to_ms:6000L ~entity_type:"k" ~key:"a" "v3"));
  let tr2, _, _ = must_ok "seal2" (Cluster.fence_seal_and_roll c) in
  check (not tr2.has_open_ended) "bounded seg#2 must set has_open_ended = false";
  check (tr2.max_valid_to_ms = Some 6000L) "bounded seg#2 must record max_valid_to_ms = Some 6000";

  (* Autonomous BLAKE2B FetchSegment repair onto p4 *)
  let rep_tr, _ = must_ok "repair" (Cluster.autonomous_repair c ~target:p4 ~seg_id:1L) in
  check (rep_tr.digest_hex = tr1.digest_hex)
    "repaired segment digest must match sealed trailer";
  let hist =
    must_ok "history" (Node.history_walk ~stream ~entity_type:"k" ~key:"a" ~limit:5 p4)
  in
  check (List.length hist = 3)
    "O(k) cross-segment history walk on repaired p4 should return all 3 revisions";

  (* Bitemporal pruning: at valid_at=250, seg#2 [5000, 6000) is pruned *)
  let segs = Cluster.collect_committed_segments c in
  let frontier = Cluster.committed_frontier c in
  let pruned_early =
    Reconstruct.reconstruct_segments ~committed_frontier:frontier ~known_at:3L
      ~valid_at:250L segs
  in
  check (pruned_early.segments_pruned >= 1)
    "seg#2 (min_valid=5000) must be pruned when reconstructing valid_at=250";
  (match Reconstruct.find_row ~stream ~entity_type:"k" ~key:"a" pruned_early with
  | Some r -> check (r.payload = "v2") "reconstruction at valid_at=250 must yield v2"
  | None -> failwith "expected row k:a at valid_at=250");

  (* Conservative pruning: at valid_at=7000, bounded seg#2 is pruned while open-ended seg#1 MUST NOT be pruned *)
  let pruned_late =
    Reconstruct.reconstruct_segments ~committed_frontier:frontier ~known_at:3L
      ~valid_at:7000L segs
  in
  check (pruned_late.segments_pruned >= 1)
    "bounded seg#2 [5000,6000) must be pruned at valid_at=7000";
  (match Reconstruct.find_row ~stream ~entity_type:"k" ~key:"a" pruned_late with
  | Some r ->
      check (r.payload = "v2")
        "open-ended seg#1 (has_open_ended=true) must still supply v2 at valid_at=7000"
  | None -> failwith "open-ended seg#1 was wrongly pruned at valid_at=7000");
  Printf.printf
    "  [PASS] gray-failure Qa=2 immunity, crash survival, zombie fence, BLAKE2B repair & conservative pruning\n"

(* 6. Direct Disk_store durability, reopen, retry dedup/conflict, torn tail & storage_full *)
let test_disk_store_durability_and_torn_tail () =
  let dir = make_temp_dir "ufs_disk_test" in
  let full_dir = make_temp_dir "ufs_disk_full" in
  Fun.protect
    ~finally:(fun () ->
      rm_rf dir;
      rm_rf full_dir)
    (fun () ->
      let stream = "uf.disk" in
      let store = must_ok "open fresh" (Disk_store.open_store ~dir ~stream ()) in
      let inp1 : Disk_store.append_input =
        {
          Disk_store.request_id = "d-req-1";
          commit_ts_ms = 100L;
          valid_from_ms = 100L;
          valid_to_ms = None;
          entity_type = "item";
          key = "x";
          kind = Frame.Live;
          refs = [];
          payload = "alpha";
        }
      in
      let inp2 : Disk_store.append_input =
        {
          Disk_store.request_id = "d-req-2";
          commit_ts_ms = 200L;
          valid_from_ms = 200L;
          valid_to_ms = None;
          entity_type = "item";
          key = "x";
          kind = Frame.Live;
          refs = [];
          payload = "beta";
        }
      in
      let inp1_conflict = { inp1 with payload = "alpha-mutated" } in
      let outcomes = Disk_store.append_batch store [ inp1; inp2; inp1; inp1_conflict ] in
      (match outcomes with
      | [ o1; o2; o3; o4 ] ->
          let r1 = must_disk_commit "batch 1" o1 in
          let r2 = must_disk_commit "batch 2" o2 in
          let r3 = must_disk_commit "batch dedup" o3 in
          check (r1.lsn = 1L && not r1.deduplicated) "req-1 must commit at LSN 1";
          check (r2.lsn = 2L && r2.rev = 2L && not r2.deduplicated)
            "req-2 must commit at LSN 2 rev 2";
          check (r3.lsn = 1L && r3.deduplicated)
            "intra-batch duplicate req-1 must return deduplicated=true at LSN 1";
          (match o4 with
          | Disk_store.Rejected _ -> ()
          | _ -> failwith "intra-batch conflicting payload must be Rejected")
      | _ -> failwith "expected 4 batch outcomes");

      let cnt1, lsn1, digest1 = must_ok "verify_disk 1" (Disk_store.verify_disk store) in
      check (cnt1 = 2 && lsn1 = 2L) "verify_disk must see 2 records up to LSN 2";
      let seg_path = (Disk_store.stats store).segment_path in
      Disk_store.close store;

      (* Reopen and verify durable replay + retry dedup/conflict *)
      let store2 = must_ok "reopen clean" (Disk_store.open_store ~dir ~stream ()) in
      let rep2 = Disk_store.recovery_report store2 in
      check (rep2.recovered_records = 2 && rep2.recovered_lsn = 2L && rep2.truncated_bytes = 0)
        "clean reopen must recover 2 records with 0 truncated bytes";
      (match Disk_store.get_key store2 ~entity_type:"item" ~key:"x" with
      | Some f -> check (f.payload = "beta" && f.lsn = 2L) "get_key must return beta"
      | None -> failwith "get_key missing after reopen");
      check (List.length (Disk_store.history_walk store2 ~entity_type:"item" ~key:"x" ~limit:10) = 2)
        "history_walk must return 2 revisions";
      let r_dedup = must_disk_commit "post-reopen dedup" (Disk_store.append store2 inp1) in
      check (r_dedup.lsn = 1L && r_dedup.deduplicated)
        "post-reopen identical retry must deduplicate at LSN 1";
      (match Disk_store.append store2 inp1_conflict with
      | Disk_store.Rejected _ -> ()
      | _ -> failwith "post-reopen conflicting retry must be Rejected");
      Disk_store.close store2;

      (* Inject 17 corrupt torn-tail bytes directly into seg-00000001.rcl *)
      let garbage = "\x00\x00\x00\x40TORN_TAIL_17B" in
      check (String.length garbage = 17) "sanity check garbage length";
      let fd = Unix.openfile seg_path [ Unix.O_WRONLY; Unix.O_APPEND ] 0 in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          let n = Unix.write_substring fd garbage 0 (String.length garbage) in
          check (n = 17) "must write all 17 torn bytes";
          Unix.fsync fd);

      (* Reopen and verify exact torn-tail truncation & continued durability *)
      let store3 = must_ok "reopen torn" (Disk_store.open_store ~dir ~stream ()) in
      let rep3 = Disk_store.recovery_report store3 in
      check (rep3.truncated_bytes = 17 && rep3.recovered_records = 2 && rep3.recovered_lsn = 2L)
        "reopen must truncate exact 17 torn tail bytes";
      check ((Disk_store.stats store3).truncated_bytes_on_open = 17)
        "stats must report truncated_bytes_on_open = 17";
      let cnt3, lsn3, digest3 = must_ok "verify_disk after torn" (Disk_store.verify_disk store3) in
      check (cnt3 = 2 && lsn3 = 2L && digest3 = digest1)
        "post-truncation verify_disk digest must match pre-corruption digest";
      let r_post =
        must_disk_commit "post-recovery append"
          (Disk_store.append store3
             {
               Disk_store.request_id = "d-req-3";
               commit_ts_ms = 300L;
               valid_from_ms = 300L;
               valid_to_ms = None;
               entity_type = "item";
               key = "x";
               kind = Frame.Live;
               refs = [];
               payload = "gamma";
             })
      in
      check (r_post.lsn = 3L && r_post.rev = 3L) "post-recovery append must succeed at LSN 3";
      Disk_store.close store3;

      (* Capacity admission control: ?max_bytes storage_full *)
      let cap_store =
        must_ok "open capped"
          (Disk_store.open_store ~dir:full_dir ~max_bytes:128 ~stream:"uf.cap" ())
      in
      (match
         Disk_store.append cap_store
           {
             Disk_store.request_id = "too-big";
             commit_ts_ms = 1L;
             valid_from_ms = 1L;
             valid_to_ms = None;
             entity_type = "blob";
             key = "k";
             kind = Frame.Live;
             refs = [];
             payload = String.make 512 'Z';
           }
       with
      | Disk_store.Rejected "storage_full" -> ()
      | Disk_store.Rejected msg ->
          failwith ("expected storage_full rejection, got: " ^ msg)
      | _ -> failwith "oversized append must be Rejected with storage_full");
      Disk_store.close cap_store);
  Printf.printf "  [PASS] Disk_store durability, reopen dedup/conflict, torn-tail recovery & storage_full\n"

(* 7. Single-key O(k) bitemporal lookup (including cross-key retractions) & key prefix scan *)
let test_single_key_bitemporal_lookup_and_prefix_scan () =
  let base_dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "recollect-keylookup-%d" (Unix.getpid ()))
  in
  let rec rm_rf path =
    if Sys.file_exists path then
      if Sys.is_directory path then (
        Array.iter (fun entry -> rm_rf (Filename.concat path entry)) (Sys.readdir path);
        Unix.rmdir path)
      else Unix.unlink path
  in
  rm_rf base_dir;
  Fun.protect
    ~finally:(fun () -> rm_rf base_dir)
    (fun () ->
      let store = must_ok "open" (Disk_store.open_store ~dir:base_dir ~stream:"uf.lk" ()) in
      Fun.protect
        ~finally:(fun () -> Disk_store.close store)
        (fun () ->
          let app req_id et key vf vt kind payload =
            match
              Disk_store.append store
                {
                  Disk_store.request_id = req_id;
                  commit_ts_ms = vf;
                  valid_from_ms = vf;
                  valid_to_ms = vt;
                  entity_type = et;
                  key;
                  kind;
                  refs = [];
                  payload;
                }
            with
            | Disk_store.Committed r -> r
            | _ -> failwith ("expected Committed for " ^ req_id)
          in
          let r1 = app "lk-1" "sensor.temp" "4" 900L None Frame.Live "42C" in
          (* Add 500 unrelated events to prove O(k) skips them *)
          let noise =
            List.init 500 (fun i ->
                {
                  Disk_store.request_id = Printf.sprintf "noise-%d" i;
                  commit_ts_ms = Int64.of_int (1000 + i);
                  valid_from_ms = Int64.of_int (1000 + i);
                  valid_to_ms = None;
                  entity_type = "uf.order";
                  key = Printf.sprintf "ord-%03d" (i mod 25);
                  kind = Frame.Live;
                  refs = [];
                  payload = "ok";
                })
          in
          ignore (Disk_store.append_batch store noise);
          let r2 = app "lk-2" "sensor.temp" "4" 905L (Some 910L) Frame.Live "96C" in
          (* Cross-key retraction targeting r2.lsn *)
          let r3 = app "lk-3" "audit.retract" "op-1" 0L None (Frame.Retract r2.lsn) "" in

          let kf = Disk_store.key_frames store ~entity_type:"sensor.temp" ~key:"4" in
          check (List.length kf = 3)
            "key_frames must inspect only the 3 relevant frames (not 500 unrelated records)";

          let call_http path query =
            Http_server.handle_request store
              { Http_server.meth = "GET"; path; query; headers = []; body = "" }
          in
          let contains sub s =
            let sl = String.length s and nl = String.length sub in
            let rec go i =
              if i + nl > sl then false
              else if String.sub s i nl = sub then true
              else go (i + 1)
            in
            go 0
          in
          (* Before retraction: valid=907 -> 96C, valid=912 -> 42C *)
          let resp_907 =
            call_http "/v1/entity"
              [
                ("type", "sensor.temp");
                ("key", "4");
                ("known_at", Int64.to_string r2.lsn);
                ("valid_at", "907");
              ]
          in
          check (resp_907.status = 200 && contains "\"payload\":\"96C\"" resp_907.body
                 && contains "\"frames_inspected\":3" resp_907.body)
            "single-key bitemporal lookup at (r2, 907) must return 96C inspecting 3 frames";

          let resp_912 =
            call_http "/v1/entity"
              [
                ("type", "sensor.temp");
                ("key", "4");
                ("known_at", Int64.to_string r2.lsn);
                ("valid_at", "912");
              ]
          in
          check (resp_912.status = 200 && contains "\"payload\":\"42C\"" resp_912.body)
            "single-key bitemporal lookup outside [905,910) must return 42C";

          (* After cross-key retraction: reappear -> 42C, suppress -> 404 *)
          let resp_reappear =
            call_http "/v1/entity"
              [
                ("type", "sensor.temp");
                ("key", "4");
                ("known_at", Int64.to_string r3.lsn);
                ("valid_at", "907");
                ("policy", "reappear");
              ]
          in
          check (resp_reappear.status = 200 && contains "\"payload\":\"42C\"" resp_reappear.body)
            "cross-key retraction under reappear must restore 42C";

          let resp_suppress =
            call_http "/v1/entity"
              [
                ("type", "sensor.temp");
                ("key", "4");
                ("known_at", Int64.to_string r3.lsn);
                ("valid_at", "907");
                ("policy", "suppress");
              ]
          in
          check (resp_suppress.status = 404 && contains "\"found\":false" resp_suppress.body)
            "cross-key retraction under suppress must return 404";

          (* Key prefix scan via Disk_store.list_keys and HTTP /v1/keys *)
          let keys_ord1 =
            Disk_store.list_keys ~entity_type:"uf.order" ~prefix:"ord-01" ~limit:5 store
          in
          check (List.length keys_ord1 = 5) "list_keys prefix=ord-01 limit=5 must return 5 keys";
          check ((List.hd keys_ord1).key = "ord-010") "list_keys must be sorted lexicographically";

          let resp_keys =
            call_http "/v1/keys" [ ("type", "uf.order"); ("prefix", "ord-00"); ("limit", "4") ]
          in
          check (resp_keys.status = 200 && contains "\"count\":4" resp_keys.body
                 && contains "\"key\":\"ord-000\"" resp_keys.body)
            "GET /v1/keys must return filtered prefix keys";
          ignore r1));
  Printf.printf "  [PASS] single-key O(k) bitemporal lookup (with cross-key retractions) & /v1/keys prefix scan\n"

let () =
  Printf.printf "Running Recollect v0 deterministic verification suite:\n";
  test_crc_and_binary_codec ();
  test_partial_write_commit_visibility ();
  test_temporal_intervals_tombstones_retractions ();
  test_evidence_observations_cyclic_graph_and_ufd_policy ();
  test_gray_failure_crash_fence_and_repair ();
  test_disk_store_durability_and_torn_tail ();
  test_single_key_bitemporal_lookup_and_prefix_scan ();
  Printf.printf "All Recollect tests passed.\n"
