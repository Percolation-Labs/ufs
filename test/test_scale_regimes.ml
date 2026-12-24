(* Correctness tests for the 5M+ opt-in scaling regimes:
   1. Tiered hot/cold segments (--hot-segments) with cold replay, history, checkpoint & reopen parity.
   2. Incremental copy-on-write Walk_index + Walk_text_index delta overlay parity (adds, updates, tombstones, edges, search, semantic join/expand).
   3. Opt-in coarse binary IVF (Vector_ivf / --vector-ivf-nlist / --vector-ivf-nprobe) bitemporal isolation & exact recall. *)

open Recollect

let ok_or_fail label = function Ok x -> x | Error e -> failwith (label ^ ": " ^ e)

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let with_temp_dir prefix f =
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> try rm_rf dir with _ -> ()) (fun () -> f dir)

let mk_inp ?(refs = []) ?(kind = Frame.Live) ~req ~et ~key ~valid_from payload : Disk_store.append_input =
  { request_id = req; kind; entity_type = et; key; schema = "v1"; payload; refs;
    valid_from_ms = valid_from; valid_to_ms = None; commit_ts_ms = valid_from;
    author = "scale-test"; basis = []; expected_rev = None; expected_lsn = None }

let assert_eq label a b = if a <> b then failwith ("assertion failed: " ^ label)

(* Test 1: Tiered hot/cold segments parity with untiered store across 6+ rolled segments *)
let test_tiered_hot_cold_segments () =
  with_temp_dir "ufs_tier_test" (fun root ->
      let d_hot = Filename.concat root "hot" and d_tier = Filename.concat root "tier" in
      Unix.mkdir d_hot 0o755; Unix.mkdir d_tier 0o755;
      let stream = "tier.test" and lineage = "lin-tier-1" in
      let s_hot = ok_or_fail "open hot" (Disk_store.open_store ~dir:d_hot ~stream ~lineage ~max_segment_bytes:12_000 ()) in
      let s_tier = ok_or_fail "open tier" (Disk_store.open_store ~dir:d_tier ~stream ~lineage ~max_segment_bytes:12_000 ~max_hot_segments:2 ()) in
      let pad = String.make 180 'x' in
      for i = 0 to 499 do
        let key = Printf.sprintf "k-%03d" (i mod 120) in
        let refs = if i > 0 && i mod 5 = 0 then [ { Frame.edge_kind = "calls"; target_stream = stream; target_type = "svc"; target_key = Printf.sprintf "k-%03d" ((i - 1) mod 120); target_rev = None } ] else [] in
        let inp = mk_inp ~refs ~req:(Printf.sprintf "r-%d" i) ~et:"svc" ~key ~valid_from:(Int64.of_int (1000 + i * 10))
            (Printf.sprintf "{\"seq\":%d,\"region\":\"eu-%d\",\"pad\":\"%s\"}" i (i mod 4) pad) in
        (match Disk_store.append s_hot inp with Disk_store.Committed _ -> () | _ -> failwith "hot append failed");
        (match Disk_store.append s_tier inp with Disk_store.Committed _ -> () | _ -> failwith "tier append failed")
      done;
      let st_h = Disk_store.stats s_hot and st_t = Disk_store.stats s_tier in
      assert_eq "record_count" st_h.record_count st_t.record_count;
      assert_eq "committed_lsn" st_h.committed_lsn st_t.committed_lsn;
      let count_segs d =
        Sys.readdir d |> Array.to_list
        |> List.filter (fun f -> String.length f > 8 && String.sub f 0 4 = "seg-" && Filename.extension f = ".rcl")
        |> List.length
      in
      let segs_h = count_segs d_hot and segs_t = count_segs d_tier in
      assert_eq "segment_count" segs_h segs_t;
      if segs_t < 6 then failwith (Printf.sprintf "expected >= 6 segments, got %d" segs_t);
      let vh = ok_or_fail "vh" (Disk_store.verify_disk s_hot) in
      assert_eq "verify_disk parity" vh (ok_or_fail "vt" (Disk_store.verify_disk s_tier));
      (* Cold replay from LSN 0 across evicted segments *)
      let rep_h = Disk_store.replay s_hot ~after_lsn:0L ~limit:600 in
      let rep_t = Disk_store.replay s_tier ~after_lsn:0L ~limit:600 in
      assert_eq "replay len" (List.length rep_h) (List.length rep_t);
      assert_eq "replay lsns" (List.map (fun (f : Frame.t) -> f.lsn) rep_h) (List.map (fun (f : Frame.t) -> f.lsn) rep_t);
      (* Cold key_frames & history_walk traversing evicted cold segments *)
      assert_eq "history_walk k-000"
        (List.map (fun (f : Frame.t) -> f.lsn) (Disk_store.history_walk s_hot ~entity_type:"svc" ~key:"k-000" ~limit:20))
        (List.map (fun (f : Frame.t) -> f.lsn) (Disk_store.history_walk s_tier ~entity_type:"svc" ~key:"k-000" ~limit:20));
      assert_eq "key_frames k-000"
        (List.length (Disk_store.key_frames s_hot ~entity_type:"svc" ~key:"k-000"))
        (List.length (Disk_store.key_frames s_tier ~entity_type:"svc" ~key:"k-000"));
      assert_eq "get_key k-000"
        (Option.map (fun (f : Frame.t) -> f.lsn) (Disk_store.get_key s_hot ~entity_type:"svc" ~key:"k-000"))
        (Option.map (fun (f : Frame.t) -> f.lsn) (Disk_store.get_key s_tier ~entity_type:"svc" ~key:"k-000"));
      (* Bitemporal reconstruction parity *)
      let snap_h = Reconstruct.reconstruct_at_time ~scope:(lineage, stream) ~known_at:st_h.committed_lsn ~valid_at:3500L (Disk_store.frames_at s_hot ~valid_at:3500L) in
      let snap_t = Reconstruct.reconstruct_at_time ~scope:(lineage, stream) ~known_at:st_t.committed_lsn ~valid_at:3500L (Disk_store.frames_at s_tier ~valid_at:3500L) in
      assert_eq "bitemporal hash parity" snap_h.canonical_hash snap_t.canonical_hash;
      (* Close and reopen tiered store from disk; verify streaming reopen & dedup *)
      Disk_store.close s_hot; Disk_store.close s_tier;
      let s_re = ok_or_fail "reopen tier" (Disk_store.open_store ~dir:d_tier ~stream ~lineage ~max_segment_bytes:12_000 ~max_hot_segments:2 ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close s_re) (fun () ->
          let st_re = Disk_store.stats s_re in
          assert_eq "reopen record_count" 500 st_re.record_count;
          assert_eq "reopen committed_lsn" 500L st_re.committed_lsn;
          assert_eq "reopen verify_disk" vh (ok_or_fail "vre" (Disk_store.verify_disk s_re));
          let snap_re = Reconstruct.reconstruct_at_time ~scope:(lineage, stream) ~known_at:500L ~valid_at:3500L (Disk_store.frames_at s_re ~valid_at:3500L) in
          assert_eq "reopen bitemporal hash" snap_h.canonical_hash snap_re.canonical_hash;
          let dup = mk_inp ~refs:[ { Frame.edge_kind = "calls"; target_stream = stream; target_type = "svc"; target_key = "k-009"; target_rev = None } ]
              ~req:"r-10" ~et:"svc" ~key:"k-010" ~valid_from:1100L (Printf.sprintf "{\"seq\":10,\"region\":\"eu-2\",\"pad\":\"%s\"}" pad) in
          (match Disk_store.append s_re dup with
          | Disk_store.Committed { deduplicated = true; _ } -> ()
          | _ -> failwith "expected deduplicated Committed after tiered reopen");
          let conflict = mk_inp ~req:"r-10" ~et:"svc" ~key:"k-010" ~valid_from:1100L "{\"seq\":10}" in
          (match Disk_store.append s_re conflict with
          | Disk_store.Rejected _ -> ()
          | _ -> failwith "expected Rejected for conflicting retry after tiered reopen")));
  Printf.printf "  [PASS] Tiered hot/cold segments: multi-segment eviction, cold replay, history, bitemporal & reopen parity\n%!"

(* Test 2: Incremental copy-on-write Walk_index + Walk_text_index delta parity *)
let test_incremental_walk_delta_parity () =
  with_temp_dir "ufs_delta_test" (fun dir ->
      let stream = "delta.test" and lineage = "lin-delta" in
      let store = ok_or_fail "open" (Disk_store.open_store ~dir ~stream ~lineage ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
          (* Seed 1,200 base rows (> 1024 threshold for incremental overlay) *)
          let batch = List.init 1200 (fun i ->
              let refs = if i > 0 then [ { Frame.edge_kind = "calls"; target_stream = stream; target_type = "svc"; target_key = Printf.sprintf "s-%04d" (i - 1); target_rev = None } ] else [] in
              mk_inp ~refs ~req:(Printf.sprintf "b-%d" i) ~et:"svc" ~key:(Printf.sprintf "s-%04d" i) ~valid_from:100L
                (Printf.sprintf "{\"region\":\"r-%d\",\"tag\":\"alpha-%d\",\"desc\":\"service billing ledger\"}" (i mod 5) (i mod 30))) in
          ignore (Disk_store.append_batch store batch);
          let cache = Snapshot_cache.create ~max_entries:8 ~incremental_index:true () in
          let lsn0 = (Disk_store.stats store).committed_lsn in
          let w0 = (Snapshot_cache.get_walk cache store ~known_at:lsn0 ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Suppress).walk in
          (* Warm text_index and field_cache on base *)
          ignore (Walk_index.text_index w0);
          ignore (Walk_index.search ~field:"region" ~value:"r-2" ~limit:20 w0);
          (* Step 1 delta: update existing rows, add new rows, add cross-edge, tombstone one base row *)
          let delta1 = [
            mk_inp ~req:"d1-add" ~et:"svc" ~key:"s-9001" ~valid_from:200L
              ~refs:[ { Frame.edge_kind = "calls"; target_stream = stream; target_type = "svc"; target_key = "s-0005"; target_rev = None } ]
              "{\"region\":\"r-2\",\"tag\":\"omega-rare\",\"desc\":\"quantum audit gateway\"}";
            mk_inp ~req:"d1-upd" ~et:"svc" ~key:"s-0010" ~valid_from:200L
              ~refs:[ { Frame.edge_kind = "calls"; target_stream = stream; target_type = "svc"; target_key = "s-9001"; target_rev = None } ]
              "{\"region\":\"r-9\",\"tag\":\"omega-rare\",\"desc\":\"updated quantum gateway\"}";
            mk_inp ~kind:Frame.Tombstone ~req:"d1-del" ~et:"svc" ~key:"s-0002" ~valid_from:200L "";
          ] in
          ignore (Disk_store.append_batch store delta1);
          let lsn1 = (Disk_store.stats store).committed_lsn in
          let r1 = Snapshot_cache.get_walk cache store ~known_at:lsn1 ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Suppress in
          assert_eq "step1 source Delta_cache" Snapshot_cache.Delta_cache r1.source;
          (* Step 2 delta: tombstone a row that was added in Step 1! *)
          let delta2 = [
            mk_inp ~kind:Frame.Tombstone ~req:"d2-del-new" ~et:"svc" ~key:"s-9001" ~valid_from:300L "";
            mk_inp ~req:"d2-add2" ~et:"svc" ~key:"s-9002" ~valid_from:300L
              ~refs:[ { Frame.edge_kind = "calls"; target_stream = stream; target_type = "svc"; target_key = "s-0010"; target_rev = None } ]
              "{\"region\":\"r-2\",\"tag\":\"omega-rare\",\"desc\":\"second quantum audit node\"}";
          ] in
          ignore (Disk_store.append_batch store delta2);
          let lsn2 = (Disk_store.stats store).committed_lsn in
          let r2 = Snapshot_cache.get_walk cache store ~known_at:lsn2 ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Suppress in
          assert_eq "step2 source Delta_cache" Snapshot_cache.Delta_cache r2.source;
          let w_inc = r2.walk in
          let w_fresh = Walk_index.create (Walk_index.snapshot w_inc) in
          (* Verify bit-for-bit parity across search (keyword, field, compound), expand (Out/In/Both), and semantic join *)
          assert_eq "kw rare parity"
            (Walk_index.search ~query:"omega-rare" ~limit:50 w_fresh)
            (Walk_index.search ~query:"omega-rare" ~limit:50 w_inc);
          assert_eq "kw quantum parity"
            (Walk_index.search ~query:"quantum" ~limit:50 w_fresh)
            (Walk_index.search ~query:"quantum" ~limit:50 w_inc);
          assert_eq "field r-2 parity"
            (Walk_index.search ~field:"region" ~value:"r-2" ~limit:30 w_fresh)
            (Walk_index.search ~field:"region" ~value:"r-2" ~limit:30 w_inc);
          assert_eq "field r-9 parity"
            (Walk_index.search ~field:"region" ~value:"r-9" ~limit:30 w_fresh)
            (Walk_index.search ~field:"region" ~value:"r-9" ~limit:30 w_inc);
          assert_eq "tombstoned s-0002 gone" None (Walk_index.find_row w_inc ~entity_type:"svc" ~key:"s-0002");
          assert_eq "tombstoned s-9001 gone" None (Walk_index.find_row w_inc ~entity_type:"svc" ~key:"s-9001");
          assert_eq "expand Both s-0010 parity"
            (Walk_index.expand ~direction:Graph_walk.Both ~start_type:"svc" ~start_key:"s-0010" ~max_depth:2 w_fresh)
            (Walk_index.expand ~direction:Graph_walk.Both ~start_type:"svc" ~start_key:"s-0010" ~max_depth:2 w_inc);
          assert_eq "expand In s-0005 parity"
            (Walk_index.expand ~direction:Graph_walk.In ~start_type:"svc" ~start_key:"s-0005" ~max_depth:2 w_fresh)
            (Walk_index.expand ~direction:Graph_walk.In ~start_type:"svc" ~start_key:"s-0005" ~max_depth:2 w_inc);
          (* Semantic candidate parity on delta index *)
          let seed = Option.get (Walk_index.find_row w_inc ~entity_type:"svc" ~key:"s-9002") in
          let sem_fresh = Walk_text_index.semantic_candidates ~entity_type:"svc" ~criterion:"quantum gateway" ~source:seed ~threshold:0.2 ~limit:10 (Walk_index.text_index w_fresh) in
          let sem_inc = Walk_text_index.semantic_candidates ~entity_type:"svc" ~criterion:"quantum gateway" ~source:seed ~threshold:0.2 ~limit:10 (Walk_index.text_index w_inc) in
          assert_eq "semantic_candidates keys parity"
            (List.map (fun ((r : Reconstruct.rel_row), _) -> r.key) sem_fresh)
            (List.map (fun ((r : Reconstruct.rel_row), _) -> r.key) sem_inc)));
  Printf.printf "  [PASS] Incremental Walk_index & Walk_text_index delta overlay: exact parity across adds, updates, tombstones & edges\n%!"

(* Test 3: Opt-in coarse binary IVF (Vector_ivf) bitemporal isolation & exact recall *)
let test_vector_ivf_opt_in () =
  let dims = 64 and n = 18_000 in
  let make_vec seed =
    let st = ref (seed * 2654435761 + 17) in
    Array.init dims (fun _ ->
        st := (!st * 1103515245 + 12345) land 0x3fffffff;
        (float_of_int (!st mod 2001) /. 1000.0) -. 1.0)
  in
  let vi_exact = Vector_index.create () in
  let vi_ivf = Vector_index.create ~ivf_nlist:64 ~ivf_nprobe:12 () in
  let rows_all = Array.init n (fun i ->
      let lsn = Int64.of_int (i + 1) in
      ({ Reconstruct.stream = "v.test"; entity_type = "doc"; key = Printf.sprintf "d-%05d" i;
         epoch = 1L; rev = 1L; lsn; valid_from_ms = 100L; valid_to_ms = None; schema = "v1"; payload = "{}";
         refs = []; basis = []; author = "t"; kind = Frame.Live } : Reconstruct.rel_row)) in
  let entries = List.init n (fun i ->
      ({ Vector_index.stream = "v.test"; entity_type = "doc"; key = Printf.sprintf "d-%05d" i;
         rev = 1L; lsn = Int64.of_int (i + 1); field = "body"; vector = make_vec (i + 1) } : Vector_index.entry_input)) in
  ignore (ok_or_fail "upsert exact" (Vector_index.upsert_batch vi_exact ~model_id:"m64" ~dims entries));
  ignore (ok_or_fail "upsert ivf" (Vector_index.upsert_batch vi_ivf ~model_id:"m64" ~dims entries));
  (* Query 1: full 18,000 rows (> 16,384 IVF threshold), must recover exact target as top-1 and score far fewer than 18,000 *)
  let target_idx = 12_345 in
  let q = make_vec (target_idx + 1) in
  let all_list = Array.to_list rows_all in
  let res_ex = ok_or_fail "search exact" (Vector_index.search_rows vi_exact ~model_id:"m64" ~query_vector:q ~k:5 all_list) in
  let res_ivf = ok_or_fail "search ivf" (Vector_index.search_rows vi_ivf ~model_id:"m64" ~query_vector:q ~k:5 all_list) in
  assert_eq "ivf top-1 exact match" (List.hd res_ex.hits).row.key (List.hd res_ivf.hits).row.key;
  if res_ivf.candidates_scored >= res_ex.candidates_scored then
    failwith (Printf.sprintf "expected IVF to score fewer candidates (%d vs %d)" res_ivf.candidates_scored res_ex.candidates_scored);
  (* Query 2: bitemporal pre-filtering — omit target_idx from visible rows; IVF must NEVER return it! *)
  let filtered_rows = List.filter (fun (r : Reconstruct.rel_row) -> r.key <> Printf.sprintf "d-%05d" target_idx) all_list in
  let res_filt = ok_or_fail "search ivf filtered" (Vector_index.search_rows vi_ivf ~model_id:"m64" ~query_vector:q ~k:10 filtered_rows) in
  if List.exists (fun (h : Vector_index.scored_row) -> h.row.key = Printf.sprintf "d-%05d" target_idx) res_filt.hits then
    failwith "bitemporal isolation violated: omitted row leaked through Vector_ivf!";
  Printf.printf "  [PASS] Opt-in Vector_ivf (n=%d, nlist=64, nprobe=12): exact top-1 hit, scored %d/%d candidates, strict bitemporal isolation\n%!"
    n res_ivf.candidates_scored res_ex.candidates_scored

(* Test 4: Read-only Bigarray Vector_mmap attach, exact/IVF parity, post-mmap tail append & corrupt fallback *)
let test_vector_mmap_sidecar () =
  with_temp_dir "ufs_vmap_test" (fun dir ->
      let vpath = Filename.concat dir "vectors.rcl" in
      let dims = 64 and n = 18_000 in
      let make_vec seed =
        let st = ref (seed * 2654435761 + 17) in
        Array.init dims (fun _ -> st := (!st * 1103515245 + 12345) land 0x3fffffff; (float_of_int (!st mod 2001) /. 1000.0) -. 1.0)
      in
      let mk_row i =
        ({ Reconstruct.stream = "vm.test"; entity_type = "doc"; key = Printf.sprintf "d-%05d" i;
           epoch = 1L; rev = 1L; lsn = Int64.of_int (i + 1); valid_from_ms = 100L; valid_to_ms = None;
           schema = "v1"; payload = "{}"; refs = []; basis = []; author = "t"; kind = Frame.Live } : Reconstruct.rel_row)
      in
      let rows_base = List.init n mk_row in
      let entries = List.init n (fun i ->
          ({ Vector_index.stream = "vm.test"; entity_type = "doc"; key = Printf.sprintf "d-%05d" i;
             rev = 1L; lsn = Int64.of_int (i + 1); field = "body"; vector = make_vec (i + 1) } : Vector_index.entry_input)) in
      let vi = Vector_index.create ~path:vpath ~ivf_nlist:64 ~ivf_nprobe:12 () in
      ignore (ok_or_fail "upsert base" (Vector_index.upsert_batch vi ~model_id:"m64" ~dims entries));
      let mpath = ok_or_fail "save_mmap" (Vector_index.save_mmap vi) in
      (* Reopen via read-only Bigarray mmap and append +5 tail vectors after mmap snapshot *)
      let vi_re = Vector_index.create ~path:vpath ~ivf_nlist:64 ~ivf_nprobe:12 () in
      let tail_entries = List.init 5 (fun j ->
          let i = n + j in
          ({ Vector_index.stream = "vm.test"; entity_type = "doc"; key = Printf.sprintf "d-%05d" i;
             rev = 1L; lsn = Int64.of_int (i + 1); field = "body"; vector = make_vec (i + 1) } : Vector_index.entry_input)) in
      ignore (ok_or_fail "upsert tail" (Vector_index.upsert_batch vi_re ~model_id:"m64" ~dims tail_entries));
      let rows_all = rows_base @ List.init 5 (fun j -> mk_row (n + j)) in
      (* Reopen AGAIN: attaches .vmap base + replays ONLY the 5 tail entries from vectors.rcl! *)
      let vi_re2 = Vector_index.create ~path:vpath ~ivf_nlist:64 ~ivf_nprobe:12 () in
      let q_base = make_vec 7778 in
      let r_base = ok_or_fail "search base" (Vector_index.search_rows vi_re2 ~model_id:"m64" ~query_vector:q_base ~k:5 rows_all) in
      assert_eq "mmap base top-1" "d-07777" (List.hd r_base.hits).row.key;
      let q_tail = make_vec (n + 4) in
      let r_tail = ok_or_fail "search tail" (Vector_index.search_rows vi_re2 ~model_id:"m64" ~query_vector:q_tail ~k:5 rows_all) in
      assert_eq "mmap post-tail top-1" (Printf.sprintf "d-%05d" (n + 3)) (List.hd r_tail.hits).row.key;
      (* Corrupt .vmap header -> must seamlessly fall back to vectors.rcl replay *)
      let fd = Unix.openfile mpath [ Unix.O_RDWR ] 0o644 in
      ignore (Unix.write fd (Bytes.of_string "BAD!") 0 4); Unix.close fd;
      let vi_fb = Vector_index.create ~path:vpath ~ivf_nlist:64 ~ivf_nprobe:12 () in
      let r_fb = ok_or_fail "search fallback" (Vector_index.search_rows vi_fb ~model_id:"m64" ~query_vector:q_base ~k:5 rows_all) in
      assert_eq "corrupt vmap fallback top-1" "d-07777" (List.hd r_fb.hits).row.key);
  Printf.printf "  [PASS] Read-only Bigarray Vector_mmap: instant attach, IVF parity, post-mmap tail replay & corrupt fallback\n%!"

let () =
  Printf.printf "=== UFS 5M+ Opt-In Scale Regimes Correctness Suite ===\n%!";
  test_tiered_hot_cold_segments ();
  test_incremental_walk_delta_parity ();
  test_vector_ivf_opt_in ();
  test_vector_mmap_sidecar ();
  Printf.printf "ALL SCALE REGIME TESTS PASSED.\n%!"
