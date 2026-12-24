open Recollect

let ok_or_fail label = function
  | Ok v -> v
  | Error e -> failwith (Printf.sprintf "%s failed: %s" label e)

let must_commit label = function
  | Disk_store.Committed r -> r
  | Disk_store.Rejected e -> failwith (Printf.sprintf "%s rejected: %s" label e)
  | Disk_store.Unresolved { reason; _ } -> failwith (Printf.sprintf "%s unresolved: %s" label reason)

let mk_input ~req ~ts ~vf ?vt ~et ~key ?(kind = Frame.Live) ?(basis = []) ?(refs = []) payload :
    Disk_store.append_input =
  {
    request_id = req;
    commit_ts_ms = ts;
    valid_from_ms = vf;
    valid_to_ms = vt;
    entity_type = et;
    key;
    kind;
    schema = "test.v1";
    author = "drill-test";
    basis;
    refs;
    payload;
    expected_rev = None;
    expected_lsn = None;
  }

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let dir = Printf.sprintf "%s/%s-%d-%06d" base prefix (Unix.getpid ()) (Random.int 999_999) in
  ok_or_fail "mkdir" (Disk_io.mkdir_p dir);
  dir

let flip_byte_and_restore path fn =
  let orig = In_channel.with_open_bin path In_channel.input_all in
  let tampered = Bytes.of_string orig in
  let idx = String.length orig / 2 in
  Bytes.set tampered idx (Char.chr ((Char.code (Bytes.get tampered idx) lxor 0x01) land 0x7f));
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_bytes oc tampered);
  Fun.protect
    ~finally:(fun () -> Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc orig))
    fn

let run () =
  Random.self_init ();
  let root = make_temp_dir "ufs-backup-retention" in
  let src_dir = Filename.concat root "src" in
  let backup_dir = Filename.concat root "backup" in
  let restore_dir = Filename.concat root "restore" in
  let bad_restore_dir = Filename.concat root "bad-restore" in
  Fun.protect
    ~finally:(fun () -> rm_rf root)
    (fun () ->
      let store =
        ok_or_fail "open src"
          (Disk_store.open_store ~dir:src_dir ~lineage:"lin-track3" ~stream:"main"
             ~max_segment_bytes:520 ())
      in
      Fun.protect
        ~finally:(fun () -> Disk_store.close store)
        (fun () ->
          let r1 =
            must_commit "r1"
              (Disk_store.append store
                 (mk_input ~req:"req-1" ~ts:1000L ~vf:1000L ~et:"user" ~key:"alice"
                    "{\"name\":\"alice\",\"role\":\"ops\"}"))
          in
          let ref_alice =
            {
              Frame.edge_kind = "reports_to";
              target_stream = "main";
              target_type = "user";
              target_key = "alice";
              target_rev = Some r1.rev;
            }
          in
          ignore
            (must_commit "r2"
               (Disk_store.append store
                  (mk_input ~req:"req-2" ~ts:1100L ~vf:1100L ~et:"user" ~key:"bob" ~refs:[ ref_alice ]
                     "{\"name\":\"bob\",\"team\":\"infra\"}")));
          let basis_c =
            { Frame.lineage = "lin-track3"; stream = "main"; epoch = 1L; lsn = r1.lsn }
          in
          let r3 =
            must_commit "r3"
              (Disk_store.append store
                 (mk_input ~req:"req-3" ~ts:1200L ~vf:1000L ~vt:5000L ~et:"doc" ~key:"d1"
                    ~basis:[ basis_c ] "{\"title\":\"bounded-validity-doc-payload\"}"))
          in
          (* Probe 1: early point in time *)
          let snap1 =
            Reconstruct.reconstruct_at_time ~scope:("lin-track3", "main")
              ~retraction_policy:Reconstruct.Reappear_earlier ~known_at:r3.lsn ~valid_at:2000L
              (Disk_store.committed_frames store)
          in
          ignore
            (must_commit "r4"
               (Disk_store.append store
                  (mk_input ~req:"req-4" ~ts:2000L ~vf:2000L ~et:"user" ~key:"alice"
                     "{\"name\":\"alice\",\"role\":\"staff-ops\",\"pad\":\"xxxxxxxxxxxx\"}")));
          ignore
            (must_commit "r5"
               (Disk_store.append store
                  (mk_input ~req:"req-5" ~ts:2100L ~vf:2100L ~et:"user" ~key:"bob"
                     ~kind:Frame.Tombstone "")));
          ignore
            (must_commit "r6"
               (Disk_store.append store
                  (mk_input ~req:"req-6" ~ts:2200L ~vf:2200L ~et:"fact" ~key:"f1"
                     "{\"v\":1,\"note\":\"initial-fact-assertion-payload\"}")));
          let r7 =
            must_commit "r7"
              (Disk_store.append store
                 (mk_input ~req:"req-7" ~ts:2300L ~vf:2300L ~et:"fact" ~key:"f1"
                    "{\"v\":2,\"note\":\"erroneous-fact-to-be-retracted\"}"))
          in
          let omit_digest = Digest.BLAKE256.to_hex (Digest.BLAKE256.string "erased-pii") in
          let r8 =
            must_commit "r8"
              (Disk_store.append store
                 (mk_input ~req:"req-8" ~ts:2400L ~vf:2400L ~et:"secret" ~key:"s1"
                    ~kind:(Frame.Omitted { size = 10; digest_hex = omit_digest; reason = "gdpr-erasure" })
                    ""))
          in
          (* Probe 2: mid history with Omitted + Tombstone + v2 fact *)
          let snap2 =
            Reconstruct.reconstruct_at_time ~scope:("lin-track3", "main")
              ~retraction_policy:Reconstruct.Reappear_earlier ~known_at:r8.lsn ~valid_at:3000L
              (Disk_store.committed_frames store)
          in
          ignore
            (must_commit "r9"
               (Disk_store.append store
                  (mk_input ~req:"req-9" ~ts:2500L ~vf:2500L ~et:"fact" ~key:"f1"
                     ~kind:(Frame.Retract r7.lsn) "")));
          (* Extra active-tail writes to guarantee >= 4 segments and non-empty active tail *)
          for i = 10 to 16 do
            ignore
              (must_commit (Printf.sprintf "r%d" i)
                 (Disk_store.append store
                    (mk_input ~req:(Printf.sprintf "req-%d" i) ~ts:(Int64.of_int (2500 + (i * 100)))
                       ~vf:(Int64.of_int (2500 + (i * 100))) ~et:"event"
                       ~key:(Printf.sprintf "ev-%d" i)
                       (Printf.sprintf "{\"seq\":%d,\"blob\":\"segment-rolling-padding-bytes-0123456789\"}" i))))
          done;
          let sealed = Disk_store.sealed_segments store in
          assert (List.length sealed >= 3);
          let orig_count, orig_lsn, orig_blake = ok_or_fail "verify src" (Disk_store.verify_disk store) in
          let last_sealed = List.hd (List.rev sealed) in
          assert (orig_lsn > last_sealed.last_lsn);
          let snap3 =
            Reconstruct.reconstruct_at_time ~scope:("lin-track3", "main")
              ~retraction_policy:Reconstruct.Suppress ~known_at:orig_lsn ~valid_at:6000L
              (Disk_store.committed_frames store)
          in
          let probes =
            [
              { Backup_drill.known_at = r3.lsn; valid_at = 2000L; expected_hash = snap1.canonical_hash; policy = Reconstruct.Reappear_earlier };
              { Backup_drill.known_at = r8.lsn; valid_at = 3000L; expected_hash = snap2.canonical_hash; policy = Reconstruct.Reappear_earlier };
              { Backup_drill.known_at = orig_lsn; valid_at = 6000L; expected_hash = snap3.canonical_hash; policy = Reconstruct.Suppress };
            ]
          in
          (* 1. Backup & tamper checks *)
          let manifest =
            ok_or_fail "backup_store" (Backup_drill.backup_store store ~backup_dir ~include_checkpoint:true ())
          in
          assert (manifest.committed_lsn = orig_lsn);
          assert (manifest.record_count = orig_count);
          assert (manifest.blake2b_256 = orig_blake);
          assert (List.length manifest.sealed_segments = List.length sealed);
          assert (Option.is_some manifest.active_ndjson);
          assert (Option.is_some manifest.checkpoint_file);
          assert (ok_or_fail "read_manifest" (Backup_drill.read_manifest ~backup_dir) = manifest);
          (* Tamper with sealed segment .ndjson -> must reject *)
          flip_byte_and_restore (Filename.concat backup_dir "seg-00000001.ndjson") (fun () ->
              match Backup_drill.restore_and_verify ~backup_dir ~restore_dir:bad_restore_dir ~probes () with
              | Error _ -> ()
              | Ok _ -> failwith "expected tamper rejection on seg-00000001.ndjson");
          rm_rf bad_restore_dir;
          (* Tamper with active-tail.ndjson -> must reject *)
          flip_byte_and_restore (Filename.concat backup_dir "active-tail.ndjson") (fun () ->
              match Backup_drill.restore_and_verify ~backup_dir ~restore_dir:bad_restore_dir ~probes () with
              | Error _ -> ()
              | Ok _ -> failwith "expected tamper rejection on active-tail.ndjson");
          rm_rf bad_restore_dir;
          (* Tamper with backup.manifest -> must reject *)
          flip_byte_and_restore (Filename.concat backup_dir "backup.manifest") (fun () ->
              match Backup_drill.read_manifest ~backup_dir with
              | Error _ -> ()
              | Ok _ -> failwith "expected tamper rejection on backup.manifest");
          (* 2. Full restore_and_verify drill *)
          let report =
            ok_or_fail "restore_and_verify"
              (Backup_drill.restore_and_verify ~backup_dir ~restore_dir ~probes ())
          in
          assert report.ok;
          assert (report.rpo_lsn = orig_lsn);
          assert (report.restored_records = orig_count);
          assert (report.blake2b_256 = orig_blake);
          assert (report.omitted_preserved = 1);
          assert (report.probes_verified = 3);
          let report_json_s = Http_json.json_to_string (Backup_drill.report_to_json report) in
          assert (String.length report_json_s > 20);
          (* Confirm restored frames match originals verbatim *)
          let rstore = ok_or_fail "reopen restored" (Disk_store.open_store ~dir:restore_dir ()) in
          Fun.protect
            ~finally:(fun () -> Disk_store.close rstore)
            (fun () ->
              assert (Disk_store.committed_frames rstore = Disk_store.committed_frames store));
          (* 3. Retention GC planning, safety watermarks, persistence, and coverage *)
          let init_st = ok_or_fail "load default retention" (Retention.load_state ~dir:src_dir) in
          assert (init_st.min_retained_lsn = 0L);
          assert (Retention.check_coverage ~dir:src_dir ~known_at:1L = Ok ());
          assert (Retention.check_retraction_target ~dir:src_dir ~target_lsn:1L = None);
          let pol_all = { Retention.max_segments = Some 2; max_bytes = None; min_keep_lsn = Int64.max_int } in
          (* Without a durable checkpoint in src_dir, NOTHING may be evicted *)
          let p_no_ckpt =
            ok_or_fail "plan without ckpt"
              (Retention.plan_gc ~dir:src_dir store ~policy:pol_all ~verified_backup_lsn:orig_lsn ())
          in
          assert (p_no_ckpt.eligible_segments = []);
          assert (p_no_ckpt.safe_watermark_lsn = 0L);
          (* Save a durable checkpoint in src_dir *)
          let ckpt = ok_or_fail "save ckpt" (Checkpoint.save ~dir:src_dir store) in
          let seg1 = List.nth sealed 0 and seg2 = List.nth sealed 1 in
          (* Backup watermark below seg1 -> refuses eviction *)
          let p_low_bkp =
            ok_or_fail "plan low bkp"
              (Retention.plan_gc ~dir:src_dir store ~policy:pol_all
                 ~verified_backup_lsn:(Int64.pred seg1.last_lsn) ())
          in
          assert (p_low_bkp.eligible_segments = []);
          (* Raft watermark caps eviction to seg1 only *)
          let p_raft =
            ok_or_fail "plan raft cap"
              (Retention.plan_gc ~dir:src_dir store ~policy:pol_all ~verified_backup_lsn:orig_lsn
                 ~raft_compacted_lsn:seg1.last_lsn ())
          in
          assert (List.map (fun (s : Disk_segment_index.t) -> s.id) p_raft.eligible_segments = [ seg1.id ]);
          (* min_keep_lsn caps eviction strictly below seg2.last_lsn *)
          let p_keep =
            ok_or_fail "plan min_keep_lsn"
              (Retention.plan_gc ~dir:src_dir store
                 ~policy:{ pol_all with min_keep_lsn = seg2.last_lsn }
                 ~verified_backup_lsn:orig_lsn ())
          in
          assert (List.map (fun (s : Disk_segment_index.t) -> s.id) p_keep.eligible_segments = [ seg1.id ]);
          (* Full backed-up + checkpointed plan keeping 2 segments (1 sealed + active) *)
          let plan =
            ok_or_fail "plan full"
              (Retention.plan_gc ~dir:src_dir store ~policy:pol_all ~verified_backup_lsn:orig_lsn ())
          in
          assert (List.length plan.eligible_segments = List.length sealed - 1);
          assert (plan.bytes_reclaimable > 0);
          let last_evicted = List.hd (List.rev plan.eligible_segments) in
          assert (plan.new_min_retained_lsn = Int64.succ last_evicted.last_lsn);
          let st =
            ok_or_fail "record_pruned"
              (Retention.record_pruned ~dir:src_dir plan ~verified_backup_lsn:orig_lsn
                 ~checkpoint_lsn:ckpt.cursor_lsn)
          in
          assert (st.min_retained_lsn = plan.new_min_retained_lsn);
          assert (ok_or_fail "reload retention" (Retention.load_state ~dir:src_dir) = st);
          (* Coverage & retraction checks against min_retained_lsn *)
          (match Retention.check_coverage ~dir:src_dir ~known_at:(Int64.pred st.min_retained_lsn) with
          | Error { min_retained_lsn; requested_known_at; _ } ->
              assert (min_retained_lsn = st.min_retained_lsn);
              assert (requested_known_at = Int64.pred st.min_retained_lsn)
          | Ok () -> failwith "expected coverage error below min_retained_lsn");
          assert (Retention.check_coverage ~dir:src_dir ~known_at:st.min_retained_lsn = Ok ());
          assert (Retention.check_coverage ~dir:src_dir ~known_at:orig_lsn = Ok ());
          assert (Option.is_some (Retention.check_retraction_target ~dir:src_dir ~target_lsn:1L));
          assert (Retention.check_retraction_target ~dir:src_dir ~target_lsn:st.min_retained_lsn = None);
          (* Wrong probe hash must be rejected *)
          let bad_probes = { (List.hd probes) with Backup_drill.expected_hash = "0000" } :: List.tl probes in
          assert (Result.is_error (Backup_drill.restore_and_verify ~backup_dir ~restore_dir:bad_restore_dir ~probes:bad_probes ()));
          rm_rf bad_restore_dir;
          (* Corrupted retention.rcl must fail closed *)
          flip_byte_and_restore (Retention.retention_path ~dir:src_dir) (fun () ->
              assert (Result.is_error (Retention.load_state ~dir:src_dir));
              assert (Result.is_error (Retention.check_coverage ~dir:src_dir ~known_at:orig_lsn));
              assert (Result.is_error (Retention.plan_gc ~dir:src_dir store ~policy:pol_all ~verified_backup_lsn:orig_lsn ())))));
  Printf.printf "PASS: backup_drill + retention tests verified\n"

let () = run ()
