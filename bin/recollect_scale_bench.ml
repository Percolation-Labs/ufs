(* Reproducible 10K-1M bitemporal storage, reopen, verify, checkpoint, walk,
   semantic join/expand, and vector extreme-scale benchmark. *)

open Recollect

let now_ms () = Unix.gettimeofday () *. 1000.0
let ok = function Ok x -> x | Error e -> failwith e

let with_temp_dir f =
  let dir = Filename.temp_file "ufs-scale-bench-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let rec rm p =
    if Sys.file_exists p then
      if Sys.is_directory p then (Array.iter (fun n -> rm (Filename.concat p n)) (Sys.readdir p); Unix.rmdir p)
      else Unix.unlink p
  in
  Fun.protect ~finally:(fun () -> rm dir) (fun () -> f dir)

let dir_stats dir =
  let bytes = ref 0 and segs = ref 0 in
  Array.iter
    (fun n ->
      let p = Filename.concat dir n in
      if String.starts_with ~prefix:"seg-" n then incr segs;
      try bytes := !bytes + (Unix.stat p).Unix.st_size with Unix.Unix_error _ -> ())
    (Sys.readdir dir);
  (!bytes, !segs)

let heap_mb () =
  let st = Gc.quick_stat () in
  float_of_int (st.Gc.heap_words * (Sys.word_size / 8)) /. (1024.0 *. 1024.0)

let make_vec dims seed =
  Array.init dims (fun i -> float_of_int (((seed * 31) + (i * 17)) mod 997 - 498) /. 500.0)

let time_ms f =
  let t0 = now_ms () in
  let res = f () in
  (now_ms () -. t0, res)

let bench_scale ~frames ~entities ~delta ~dims ~run_extreme dir =
  let store = ok (Disk_store.open_store ~dir ~stream:"bench" ~max_retry_entries:10_000 ()) in
  let base_frames = frames - delta in
  let t_ingest, () =
    time_ms (fun () ->
        let batch_sz = 500 in
        let rec loop i =
          if i >= base_frames then ()
          else
            let n = min batch_sz (base_frames - i) in
            let batch =
              List.init n (fun j ->
                  let idx = i + j in
                  let k = idx mod entities in
                  let et = if k mod 5 = 0 then "package" else if k mod 5 = 1 then "advisory" else "service" in
                  let refs : Frame.ref_edge list =
                    if et = "service" then
                      [ { edge_kind = "depends_on"; target_stream = "bench";
                          target_type = "package"; target_key = Printf.sprintf "e-%d" ((k / 5) * 5);
                          target_rev = None } ]
                    else []
                  in
                  ({
                    Disk_store.request_id = Printf.sprintf "b-%d" idx;
                    commit_ts_ms = Int64.of_int (1000 + idx);
                    valid_from_ms = Int64.of_int (1000 + idx);
                    valid_to_ms = None; entity_type = et; key = Printf.sprintf "e-%d" k;
                    kind = Frame.Live; schema = "bench.scale@1"; author = "bench:v1";
                    basis = []; refs;
                    payload = Printf.sprintf "{\"env\":\"prod\",\"rev_n\":%d,\"summary\":\"node %d payments\"}" (idx / entities + 1) k;
                    expected_rev = None; expected_lsn = None;
                  } : Disk_store.append_input))
            in
            ignore (Disk_store.append_batch store batch);
            loop (i + n)
        in
        loop 0)
  in
  let t_ckpt_save, _ = time_ms (fun () -> ok (Checkpoint.save ~dir store)) in
  let rec write_delta off =
    if off >= delta then ()
    else
      let n = min 500 (delta - off) in
      let batch =
        List.init n (fun j ->
            let idx = base_frames + off + j in
            let k = idx mod entities in
            ({
              Disk_store.request_id = Printf.sprintf "d-%d" idx;
              commit_ts_ms = Int64.of_int (1000 + idx);
              valid_from_ms = Int64.of_int (1000 + idx);
              valid_to_ms = None; entity_type = "service"; key = Printf.sprintf "e-%d" k;
              kind = Frame.Live; schema = "bench.scale@1"; author = "bench:v1";
              basis = []; refs = [];
              payload = Printf.sprintf "{\"env\":\"prod\",\"delta\":%d}" (off + j);
              expected_rev = None; expected_lsn = None;
            } : Disk_store.append_input))
      in
      ignore (Disk_store.append_batch store batch);
      write_delta (off + n)
  in
  write_delta 0;
  let disk_b, segs = dir_stats dir in
  Disk_store.close store;

  (* Cold reopen + verify on multi-segment store *)
  let t_reopen, store = time_ms (fun () -> ok (Disk_store.open_store ~dir ~stream:"bench" ~max_retry_entries:10_000 ())) in
  Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let t_verify, _ = time_ms (fun () -> ok (Disk_store.verify_disk store)) in
      let st = Disk_store.stats store in
      let k_head = st.committed_lsn in

      let t_full, s_full =
        time_ms (fun () ->
            Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream) ~known_at:k_head
              ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier
              (Disk_store.frames_at store ~valid_at:Int64.max_int))
      in
      let cache = Snapshot_cache.create ~max_entries:16 () in
      let t_ckpt_read, r_ckpt =
        time_ms (fun () ->
            Snapshot_cache.get cache store ~known_at:k_head ~valid_at:Int64.max_int
              ~retraction_policy:Reconstruct.Reappear_earlier)
      in
      if r_ckpt.snapshot.canonical_hash <> s_full.canonical_hash then failwith "checkpoint canonical_hash mismatch";
      let t_hit, r_hit =
        time_ms (fun () ->
            Snapshot_cache.get cache store ~known_at:k_head ~valid_at:Int64.max_int
              ~retraction_policy:Reconstruct.Reappear_earlier)
      in
      if r_hit.source <> Snapshot_cache.Cache_hit then failwith "expected Cache_hit";

      let idx = Secondary_index_live.create store in
      ignore (Secondary_index_live.index idx);
      let req path query : Http_server.request = { meth = "GET"; path; query; headers = []; body = "" } in
      let t_cat, _ = time_ms (fun () -> Http_server.handle_request ~index:idx ~cache store (req "/v1/catalog" [])) in
      let t_idx, _ = time_ms (fun () -> Http_server.handle_request ~index:idx ~cache store (req "/v1/index" [ ("q", "node 10"); ("limit", "5") ])) in
      let t_grp, _ = time_ms (fun () -> Http_server.handle_request ~index:idx ~cache store (req "/v1/graph" [ ("type", "package"); ("key", "e-0"); ("direction", "in"); ("depth", "1") ])) in
      let t_ent, _ = time_ms (fun () -> Http_server.handle_request ~index:idx ~cache store (req "/v1/entity" [ ("type", "package"); ("key", "e-0"); ("known_at", Int64.to_string k_head) ])) in
      let t_walk = t_cat +. t_idx +. t_grp +. t_ent in

      (* Bounded semantic join + expand at scale *)
      let post path body : Http_server.request = { meth = "POST"; path; query = []; headers = []; body } in
      let t_sjoin, _ =
        time_ms (fun () ->
            Http_server.handle_request ~index:idx ~cache store
              (post "/v1/semantic/join"
                 {|{"left":{"entity_type":"advisory","query":"node 1"},"right":{"entity_type":"service","query":"node 1"},
                    "criterion":"advisory impacts service","candidate_threshold":0.2,
                    "budget":{"max_judgements":32,"max_frontier":8,"max_candidates_per_row":16}}|} ))
      in
      let t_sexp, _ =
        time_ms (fun () ->
            Http_server.handle_request ~index:idx ~cache store
              (post "/v1/semantic/expand"
                 {|{"seed":{"keys":[{"entity_type":"package","key":"e-0"}]},"target_type":"service",
                    "criterion":"depends on package","direction":"in","use_stored_edges":true,
                    "budget":{"max_judgements":32,"max_frontier":8,"max_rounds":2}}|} ))
      in

      let live_rows = s_full.rows in
      let n_live = List.length live_rows in
      let vpath = Filename.concat dir "vectors.rcl" in
      let vecs = Vector_index.create ~path:vpath () in
      let entries =
        List.mapi
          (fun i (r : Reconstruct.rel_row) ->
            ({
              Vector_index.stream = r.stream; entity_type = r.entity_type; key = r.key;
              rev = r.rev; lsn = r.lsn; field = "summary"; vector = make_vec dims (i + 1);
            } : Vector_index.entry_input))
          live_rows
      in
      let t_vingest, _ =
        time_ms (fun () -> ok (Vector_index.upsert_batch vecs ~model_id:"bench@256" ~dims ~indexed_up_to_lsn:k_head entries))
      in
      let vbytes = (Unix.stat vpath).Unix.st_size in
      let t_vreload, vecs2 = time_ms (fun () -> Vector_index.create ~path:vpath ()) in
      let qvec = make_vec dims 42 in
      let t_vsearch, _ =
        time_ms (fun () -> ok (Vector_index.search_rows vecs2 ~model_id:"bench@256" ~query_vector:qvec ~k:10 live_rows))
      in
      let subset10 = List.filteri (fun i _ -> i mod 10 = 0) live_rows in
      let t_vsearch10, _ =
        time_ms (fun () -> ok (Vector_index.search_rows vecs2 ~model_id:"bench@256" ~query_vector:qvec ~k:10 subset10))
      in
      let v_rate = if t_vingest <= 0.0 then 0.0 else float_of_int n_live /. (t_vingest /. 1000.0) in
      Printf.printf
        "| %7d f / %6d live | %7.0f f/s | %5.1f MB (%2ds) | %6.1f ms | %6.1f ms | %6.1f ms | %6.1f ms | %5.3f ms | %6.1f ms | %5.1f / %5.1f ms | %6.1f ms / %3d B/v / %5.2f ms (10%%: %4.2f) | %5.0f MB |\n%!"
        frames n_live (float_of_int base_frames /. (t_ingest /. 1000.0))
        (float_of_int disk_b /. (1024.0 *. 1024.0)) segs
        t_reopen t_verify t_full t_ckpt_read t_hit t_walk t_sjoin t_sexp
        t_vreload (if n_live = 0 then 0 else vbytes / n_live) t_vsearch t_vsearch10 (heap_mb ());
      if run_extreme then
        Printf.printf
          "    breakdown: ckpt_save=%.1fms | walk=(cat=%.1f idx=%.1f graph=%.1f ent=%.1f) | vec_ingest=%.0f v/s (%.1f MB)\n%!"
          t_ckpt_save t_cat t_idx t_grp t_ent v_rate (float_of_int vbytes /. (1024.0 *. 1024.0)))

let () =
  let max_frames = ref 100_000 and dims = ref 256 and extreme = ref false in
  Arg.parse
    [
      ("--max-frames", Arg.Set_int max_frames, "N Max frame tier (default 100000)");
      ("--dims", Arg.Set_int dims, "D Vector dimensions (default 256)");
      ("--extreme", Arg.Set extreme, "Run extreme scale tiers up to 1,000,000 frames");
    ]
    (fun _ -> ())
    "recollect_scale_bench [--max-frames N] [--dims D] [--extreme]";
  if !extreme && !max_frames < 1_000_000 then max_frames := 1_000_000;
  Printf.printf "=== Recollect Extreme Scale Benchmark (Disk + Reopen + Verify + Ckpt + Walk + Semantic + Vector) ===\n";
  Printf.printf "| Workload               | Ingest      | Disk (Segs)    | Reopen    | Verify    | Full Fold | Ckpt+Delta| RAM Hit  | 4T Walk   | SemJoin / Exp    | Vec Reload / Disk / Search (100%% / 10%%)    | Heap    |\n";
  Printf.printf "|------------------------|-------------|----------------|-----------|-----------|-----------|-----------|----------|-----------|------------------|---------------------------------------------|---------|\n%!";
  let tiers =
    if !extreme then
      [
        (100_000, 20_000, 100);
        (250_000, 50_000, 500);
        (500_000, 100_000, 1_000);
        (1_000_000, 200_000, 1_000);
      ]
    else
      [ (10_000, 2_000, 100); (50_000, 10_000, 100); (100_000, 2_000, 100); (100_000, 20_000, 100) ]
  in
  tiers
  |> List.filter (fun (f, _, _) -> f <= !max_frames)
  |> List.iter (fun (frames, entities, delta) ->
         with_temp_dir (bench_scale ~frames ~entities ~delta ~dims:!dims ~run_extreme:!extreme))
