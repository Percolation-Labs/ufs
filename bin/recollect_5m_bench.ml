(* 5,000,000-frame tiered hot/cold storage benchmark + 1,000,000 x 256d
   vector Exact vs. opt-in coarse binary IVF benchmark. *)

open Recollect

let now_ms () = Unix.gettimeofday () *. 1000.0
let ok = function Ok x -> x | Error e -> failwith e
let time_ms f = let t0 = now_ms () in let r = f () in (now_ms () -. t0, r)

let heap_mb () =
  let st = Gc.quick_stat () in
  float_of_int (st.Gc.heap_words * (Sys.word_size / 8)) /. (1024.0 *. 1024.0)

let bench_iters n f =
  let arr = Array.make n 0.0 in
  for i = 0 to n - 1 do let dt, _ = time_ms f in arr.(i) <- dt done;
  Array.sort Float.compare arr;
  (arr.(n / 2), arr.(min (n - 1) ((n * 95) / 100)))

let with_temp_dir f =
  let dir = Filename.temp_file "ufs-5m-bench-" "" in
  Unix.unlink dir; Unix.mkdir dir 0o700;
  let rec rm p =
    if Sys.file_exists p then
      if Sys.is_directory p then (Array.iter (fun n -> rm (Filename.concat p n)) (Sys.readdir p); Unix.rmdir p)
      else Unix.unlink p
  in
  Fun.protect ~finally:(fun () -> try rm dir with _ -> ()) (fun () -> f dir)

let dir_stats dir =
  let bytes = ref 0 and segs = ref 0 and hint_bytes = ref 0 in
  Array.iter (fun n ->
      let p = Filename.concat dir n in
      let sz = try (Unix.stat p).Unix.st_size with Unix.Unix_error _ -> 0 in
      if String.starts_with ~prefix:"seg-" n && Filename.extension n = ".rcl" then incr segs;
      if Filename.extension n = ".hint" then hint_bytes := !hint_bytes + sz;
      bytes := !bytes + sz) (Sys.readdir dir);
  (!bytes, !segs, !hint_bytes)

let bench_tiered_5m ~frames ~entities ~hot_segments ~delta dir =
  Printf.printf "\n=== Part A: %d-Frame Tiered Hot/Cold Storage (entities=%d, hot_segments=%d) ===\n%!"
    frames entities hot_segments;
  let store = ok (Disk_store.open_store ~dir ~stream:"bench5m" ~max_retry_entries:10_000 ~max_hot_segments:hot_segments ()) in
  let base_frames = frames - delta and t0 = now_ms () and batch_sz = 1000 in
  let rec loop i =
    if i < base_frames then (
      let n = min batch_sz (base_frames - i) in
      let batch = List.init n (fun j ->
          let idx = i + j in let k = idx mod entities in
          ({ Disk_store.request_id = Printf.sprintf "t-%d" idx; commit_ts_ms = Int64.of_int (1000 + idx);
             valid_from_ms = Int64.of_int (1000 + idx); valid_to_ms = None;
             entity_type = (if k mod 5 = 0 then "package" else "service"); key = Printf.sprintf "e-%d" k;
             kind = Frame.Live; schema = "bench.5m@1"; author = "bench:5m"; basis = []; refs = [];
             payload = Printf.sprintf "{\"env\":\"prod\",\"rev_n\":%d,\"summary\":\"node %d\"}" (idx / entities + 1) k;
             expected_rev = None; expected_lsn = None } : Disk_store.append_input)) in
      ignore (Disk_store.append_batch store batch);
      let next = i + n in
      if next mod 1_000_000 = 0 then (
        let dt = now_ms () -. t0 and db, segs, _ = dir_stats dir in
        Printf.printf "  [milestone %dM] %.0f f/s | disk=%.1f MB (%d segs) | heap=%.0f MB\n%!"
          (next / 1_000_000) (float_of_int next /. (dt /. 1000.0)) (float_of_int db /. (1024.0 *. 1024.0)) segs (heap_mb ()));
      loop next)
  in
  loop 0;
  let t_ingest = now_ms () -. t0 in
  let t_ckpt_save, _ = time_ms (fun () -> ok (Checkpoint.save ~dir store)) in
  let d_batch = List.init delta (fun j ->
      let idx = base_frames + j in
      ({ Disk_store.request_id = Printf.sprintf "td-%d" idx; commit_ts_ms = Int64.of_int (1000 + idx);
         valid_from_ms = Int64.of_int (1000 + idx); valid_to_ms = None; entity_type = "service";
         key = Printf.sprintf "e-%d" (idx mod entities); kind = Frame.Live; schema = "bench.5m@1";
         author = "bench:5m"; basis = []; refs = []; payload = Printf.sprintf "{\"delta\":%d}" j;
         expected_rev = None; expected_lsn = None } : Disk_store.append_input)) in
  ignore (Disk_store.append_batch store d_batch);
  let disk_b, segs, hint_b = dir_stats dir and peak_heap = heap_mb () in
  Disk_store.close store; Gc.full_major ();
  let t_reopen, store = time_ms (fun () ->
      ok (Disk_store.open_store ~dir ~stream:"bench5m" ~max_retry_entries:10_000 ~max_hot_segments:hot_segments ())) in
  Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let reopen_heap = heap_mb () in
      let t_verify, (vr, vlsn, _) = time_ms (fun () -> ok (Disk_store.verify_disk store)) in
      let t_cold_rep, rep = time_ms (fun () -> Disk_store.replay store ~after_lsn:0L ~limit:1000) in
      let t_cold_hist, hist = time_ms (fun () -> Disk_store.history_walk store ~entity_type:"package" ~key:"e-0" ~limit:20) in
      let cache = Snapshot_cache.create ~max_entries:8 ~incremental_index:true () and st = Disk_store.stats store in
      let t_ckpt_read, r_ckpt = time_ms (fun () ->
          Snapshot_cache.get cache store ~known_at:st.committed_lsn ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier) in
      let t_walk_b, _ = time_ms (fun () ->
          Snapshot_cache.get_walk cache store ~known_at:st.committed_lsn ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier) in
      Printf.printf
        "  SUMMARY: ingest=%.0f f/s (%.1fs) | disk=%.1f MB (%d segs, hints=%.1f MB) | ingest_heap=%.0f MB\n"
        (float_of_int base_frames /. (t_ingest /. 1000.0)) (t_ingest /. 1000.0)
        (float_of_int disk_b /. (1024.0 *. 1024.0)) segs (float_of_int hint_b /. (1024.0 *. 1024.0)) peak_heap;
      Printf.printf
        "  REOPEN/VERIFY: snap_reopen=%.1f ms (heap=%.0f MB) | par_verify=%.1f ms (recs=%d lsn=%Ld)\n"
        t_reopen reopen_heap t_verify vr vlsn;
      Printf.printf
        "  COLD/CKPT: cold_replay(1000)=%.2f ms (%d) | cold_hist(20)=%.2f ms (%d) | ckpt_save=%.1f ms | ckpt+delta(%d)=%.1f ms (%s) | walk_build=%.1f ms\n%!"
        t_cold_rep (List.length rep) t_cold_hist (List.length hist) t_ckpt_save delta t_ckpt_read
        (Snapshot_cache.source_to_string r_ckpt.source) t_walk_b);
  (* Tier 2 crash recovery: unlink keydir.snap, reopen via .hint + hot tail *)
  Disk_keydir_snap.remove ~dir; Gc.full_major ();
  let t_hint_reopen, s_h = time_ms (fun () ->
      ok (Disk_store.open_store ~dir ~stream:"bench5m" ~max_retry_entries:10_000 ~max_hot_segments:hot_segments ())) in
  let hint_heap = heap_mb () in
  Disk_store.close s_h;
  (* Tier 3 disaster recovery: unlink keydir.snap + all .hint files, reopen via 8D parallel raw scan *)
  Disk_keydir_snap.remove ~dir;
  Array.iter (fun n -> if Filename.extension n = ".hint" then try Unix.unlink (Filename.concat dir n) with _ -> ()) (Sys.readdir dir);
  Gc.full_major ();
  let t_raw_reopen, s2 = time_ms (fun () ->
      ok (Disk_store.open_store ~dir ~stream:"bench5m" ~max_retry_entries:10_000 ~max_hot_segments:hot_segments ())) in
  let raw_heap = heap_mb () in
  Disk_store.close s2;
  Printf.printf "  CRASH/DR LADDER: hint_reopen=%.1f ms (heap=%.0f MB) | no_hint_8d_raw=%.1f ms (heap=%.0f MB)\n%!"
    t_hint_reopen hint_heap t_raw_reopen raw_heap

let make_vec dims seed =
  let st = ref (seed * 2654435761 + 17) in
  Array.init dims (fun _ ->
      st := (!st * 1103515245 + 12345) land 0x3fffffff;
      (float_of_int (!st mod 2001) /. 1000.0) -. 1.0)

let bench_vectors_1m ~n_vecs ~dims ~nlist ~nprobe =
  Printf.printf "\n=== Part B: %d x %dd Vector Search (Exact vs Opt-In Coarse Binary IVF nlist=%d nprobe=%d) ===\n%!"
    n_vecs dims nlist nprobe;
  let rows_arr = Array.init n_vecs (fun i ->
      let lsn = Int64.of_int (i + 1) in
      ({ Reconstruct.stream = "v1m"; entity_type = "doc"; key = Printf.sprintf "d-%07d" i;
         epoch = 1L; rev = 1L; lsn; valid_from_ms = 100L; valid_to_ms = None; kind = Frame.Live;
         schema = "v1"; author = "b"; basis = []; refs = []; payload = "{}" } : Reconstruct.rel_row)) in
  let live_rows = Array.to_list rows_arr in
  let sub10 = List.filteri (fun i _ -> i mod 10 = 0) live_rows in
  let sub1 = List.filteri (fun i _ -> i mod 100 = 0) live_rows in
  let vi_ex = Vector_index.create () in
  let vi_ivf = Vector_index.create ~ivf_nlist:nlist ~ivf_nprobe:nprobe () in
  let t_up0 = now_ms () and chunk = 50_000 in
  let rec load i =
    if i < n_vecs then (
      let c = min chunk (n_vecs - i) in
      let batch = List.init c (fun j ->
          let idx = i + j in
          let r = Array.unsafe_get rows_arr idx in
          ({ Vector_index.stream = r.stream; entity_type = r.entity_type; key = r.key;
             rev = r.rev; lsn = r.lsn; field = "emb"; vector = make_vec dims (idx + 1) } : Vector_index.entry_input)) in
      ignore (ok (Vector_index.upsert_batch vi_ex ~model_id:"m256" ~dims batch));
      ignore (ok (Vector_index.upsert_batch vi_ivf ~model_id:"m256" ~dims batch));
      load (i + c))
  in
  load 0;
  Printf.printf "  Loaded %d vectors into both indexes in %.1f s (heap=%.0f MB)\n%!"
    n_vecs ((now_ms () -. t_up0) /. 1000.0) (heap_mb ());
  let q = make_vec dims 777_777 in
  let t_ex_build, ex_res = time_ms (fun () -> ok (Vector_index.search_rows vi_ex ~model_id:"m256" ~query_vector:q ~k:10 live_rows)) in
  let t_ivf_build, ivf_res = time_ms (fun () -> ok (Vector_index.search_rows vi_ivf ~model_id:"m256" ~query_vector:q ~k:10 live_rows)) in
  let ex100_p50, ex100_p95 = bench_iters 5 (fun () -> ok (Vector_index.search_rows vi_ex ~model_id:"m256" ~query_vector:q ~k:10 live_rows)) in
  let ivf100_p50, ivf100_p95 = bench_iters 15 (fun () -> ok (Vector_index.search_rows vi_ivf ~model_id:"m256" ~query_vector:q ~k:10 live_rows)) in
  let ex10_p50, ex10_p95 = bench_iters 5 (fun () -> ok (Vector_index.search_rows vi_ex ~model_id:"m256" ~query_vector:q ~k:10 sub10)) in
  let ivf10_p50, ivf10_p95 = bench_iters 15 (fun () -> ok (Vector_index.search_rows vi_ivf ~model_id:"m256" ~query_vector:q ~k:10 sub10)) in
  let ex1_p50, ex1_p95 = bench_iters 15 (fun () -> ok (Vector_index.search_rows vi_ex ~model_id:"m256" ~query_vector:q ~k:10 sub1)) in
  (* Measure top-1 recall across 20 queries *)
  let hits = ref 0 in
  for qid = 1 to 20 do
    let qv = make_vec dims (qid * 37_123) in
    let r_e = ok (Vector_index.search_rows vi_ex ~model_id:"m256" ~query_vector:qv ~k:1 live_rows) in
    let r_i = ok (Vector_index.search_rows vi_ivf ~model_id:"m256" ~query_vector:qv ~k:1 live_rows) in
    if (List.hd r_e.hits).row.key = (List.hd r_i.hits).row.key then incr hits
  done;
  Printf.printf "  EXACT  : build=%.1f ms | 100%%=%.2f/%.2f ms | 10%%=%.2f/%.2f ms | 1%%=%.2f/%.2f ms (scored=%d)\n"
    t_ex_build ex100_p50 ex100_p95 ex10_p50 ex10_p95 ex1_p50 ex1_p95 ex_res.candidates_scored;
  Printf.printf "  IVF    : build=%.1f ms | 100%%=%.2f/%.2f ms | 10%%=%.2f/%.2f ms | top1_recall=%d/20 (scored=%d/%d)\n%!"
    t_ivf_build ivf100_p50 ivf100_p95 ivf10_p50 ivf10_p95 !hits ivf_res.candidates_scored ex_res.candidates_scored;
  (* Read-only Bigarray Vector_mmap save + instant reopen + off-heap IVF search *)
  with_temp_dir (fun vdir ->
      let vpath = Filename.concat vdir "vectors.rcl" in
      let vi_p = Vector_index.create ~path:vpath ~ivf_nlist:nlist ~ivf_nprobe:nprobe () in
      let rec load_p i =
        if i < n_vecs then (
          let c = min chunk (n_vecs - i) in
          let batch = List.init c (fun j ->
              let idx = i + j in let r = Array.unsafe_get rows_arr idx in
              ({ Vector_index.stream = r.stream; entity_type = r.entity_type; key = r.key;
                 rev = r.rev; lsn = r.lsn; field = "emb"; vector = make_vec dims (idx + 1) } : Vector_index.entry_input)) in
          ignore (ok (Vector_index.upsert_batch vi_p ~model_id:"m256" ~dims batch));
          load_p (i + c))
      in
      load_p 0;
      let t_msave, mpath = time_ms (fun () -> ok (Vector_index.save_mmap vi_p)) in
      let msize_mb = float_of_int (Unix.stat mpath).Unix.st_size /. (1024.0 *. 1024.0) in
      Gc.full_major ();
      let heap_before = heap_mb () in
      let t_mopen, vi_mm = time_ms (fun () -> Vector_index.create ~path:vpath ~ivf_nlist:nlist ~ivf_nprobe:nprobe ()) in
      let heap_after = heap_mb () in
      let _, mm_res = time_ms (fun () -> ok (Vector_index.search_rows vi_mm ~model_id:"m256" ~query_vector:q ~k:10 live_rows)) in
      let mm100_p50, mm100_p95 = bench_iters 15 (fun () -> ok (Vector_index.search_rows vi_mm ~model_id:"m256" ~query_vector:q ~k:10 live_rows)) in
      let mm10_p50, mm10_p95 = bench_iters 15 (fun () -> ok (Vector_index.search_rows vi_mm ~model_id:"m256" ~query_vector:q ~k:10 sub10)) in
      let mm_hits = ref 0 in
      for qid = 1 to 20 do
        let qv = make_vec dims (qid * 37_123) in
        let r_e = ok (Vector_index.search_rows vi_ex ~model_id:"m256" ~query_vector:qv ~k:1 live_rows) in
        let r_m = ok (Vector_index.search_rows vi_mm ~model_id:"m256" ~query_vector:qv ~k:1 live_rows) in
        if (List.hd r_e.hits).row.key = (List.hd r_m.hits).row.key then incr mm_hits
      done;
      Printf.printf
        "  MMAP   : save=%.1f ms (%.1f MB) | ATTACH=%.2f ms (heap_delta=%.1f MB) | 100%%=%.2f/%.2f ms | 10%%=%.2f/%.2f ms | top1_recall=%d/20 (scored=%d)\n%!"
        t_msave msize_mb t_mopen (max 0.0 (heap_after -. heap_before)) mm100_p50 mm100_p95 mm10_p50 mm10_p95 !mm_hits mm_res.candidates_scored)

let () =
  let frames = ref 5_000_000 and entities = ref 100_000 and hot = ref 2 in
  let vecs = ref 1_000_000 and dims = ref 256 and nlist = ref 512 and nprobe = ref 24 in
  let skip_5m = ref false and skip_vec = ref false in
  Arg.parse
    [ ("--frames", Arg.Set_int frames, "N Frames for Part A (default 5000000)");
      ("--entities", Arg.Set_int entities, "E Distinct live entities (default 100000)");
      ("--hot-segments", Arg.Set_int hot, "K Hot segments (default 2)");
      ("--vecs", Arg.Set_int vecs, "V Vector count for Part B (default 1000000)");
      ("--dims", Arg.Set_int dims, "D Vector dims (default 256)");
      ("--nlist", Arg.Set_int nlist, "L IVF centroids (default 512)");
      ("--nprobe", Arg.Set_int nprobe, "P IVF buckets probed (default 24)");
      ("--skip-5m", Arg.Set skip_5m, "Skip Part A");
      ("--skip-vec", Arg.Set skip_vec, "Skip Part B") ]
    (fun _ -> ()) "recollect_5m_bench [options]";
  if not !skip_5m then with_temp_dir (bench_tiered_5m ~frames:!frames ~entities:!entities ~hot_segments:!hot ~delta:1_000);
  if not !skip_vec then (Gc.full_major (); bench_vectors_1m ~n_vecs:!vecs ~dims:!dims ~nlist:!nlist ~nprobe:!nprobe)
