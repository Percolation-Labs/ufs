(* Reproducible 10K-100K bitemporal read, checkpoint, walk, and vector scale benchmark. *)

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

let make_vec dims seed =
  Array.init dims (fun i ->
      let x = float_of_int (((seed * 31) + (i * 17)) mod 997 - 498) in
      x /. 500.0)

let time_ms f =
  let t0 = now_ms () in
  let res = f () in
  (now_ms () -. t0, res)

let bench_scale ~frames ~entities ~delta ~dims dir =
  let store = ok (Disk_store.open_store ~dir ~stream:"bench" ~max_retry_entries:10_000 ()) in
  Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let base_frames = frames - delta in
      let t_ingest, () =
        time_ms (fun () ->
            let batch_sz = 200 in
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
                        payload = Printf.sprintf "{\"env\":\"prod\",\"rev_n\":%d,\"summary\":\"node %d\"}" (idx / entities + 1) k;
                        expected_rev = None; expected_lsn = None;
                      } : Disk_store.append_input))
                in
                ignore (Disk_store.append_batch store batch);
                loop (i + n)
            in
            loop 0)
      in
      let t_ckpt_save, _ = time_ms (fun () -> ok (Checkpoint.save ~dir store)) in
      (* Append delta frames after checkpoint *)
      let delta_batch =
        List.init delta (fun j ->
            let idx = base_frames + j in
            let k = idx mod entities in
            ({
              Disk_store.request_id = Printf.sprintf "d-%d" idx;
              commit_ts_ms = Int64.of_int (1000 + idx);
              valid_from_ms = Int64.of_int (1000 + idx);
              valid_to_ms = None; entity_type = "service"; key = Printf.sprintf "e-%d" k;
              kind = Frame.Live; schema = "bench.scale@1"; author = "bench:v1";
              basis = []; refs = [];
              payload = Printf.sprintf "{\"env\":\"prod\",\"delta\":%d}" j;
              expected_rev = None; expected_lsn = None;
            } : Disk_store.append_input))
      in
      ignore (Disk_store.append_batch store delta_batch);
      let st = Disk_store.stats store in
      let k_head = st.committed_lsn in

      (* 1. Cold full fold (no checkpoint, no cache) *)
      let t_full, s_full =
        time_ms (fun () ->
            Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream) ~known_at:k_head
              ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier
              (Disk_store.frames_at store ~valid_at:Int64.max_int))
      in
      (* 2. Cold cache with durable Checkpoint auto-resume (+delta) *)
      let cache = Snapshot_cache.create ~max_entries:16 () in
      let t_ckpt_read, r_ckpt =
        time_ms (fun () ->
            Snapshot_cache.get cache store ~known_at:k_head ~valid_at:Int64.max_int
              ~retraction_policy:Reconstruct.Reappear_earlier)
      in
      if r_ckpt.snapshot.canonical_hash <> s_full.canonical_hash then
        failwith "checkpoint canonical_hash mismatch";
      (* 3. Warm O(1) cache hit vs Real 4-turn lazy agent walk (catalog -> index -> graph -> entity) *)
      let t_hit, r_hit =
        time_ms (fun () ->
            Snapshot_cache.get cache store ~known_at:k_head ~valid_at:Int64.max_int
              ~retraction_policy:Reconstruct.Reappear_earlier)
      in
      if r_hit.source <> Snapshot_cache.Cache_hit then failwith "expected Cache_hit";
      let idx = Secondary_index_live.create store in
      ignore (Secondary_index_live.index idx);
      let t_walk, () =
        time_ms (fun () ->
            let req path query : Http_server.request = { meth = "GET"; path; query; headers = []; body = "" } in
            ignore (Http_server.handle_request ~index:idx ~cache store (req "/v1/catalog" []));
            ignore (Http_server.handle_request ~index:idx ~cache store (req "/v1/index" [ ("q", "node 10"); ("limit", "5") ]));
            ignore (Http_server.handle_request ~index:idx ~cache store (req "/v1/graph" [ ("type", "package"); ("key", "e-0"); ("direction", "in"); ("depth", "1") ]));
            ignore (Http_server.handle_request ~index:idx ~cache store (req "/v1/entity" [ ("type", "package"); ("key", "e-0"); ("known_at", Int64.to_string k_head) ])))
      in
      (* 4. Vector sidecar ingest, compact binary disk size, cold reload, pre-filtered search *)
      let vpath = Filename.concat dir "vectors.rcl" in
      let vecs = Vector_index.create ~path:vpath () in
      let live_rows = s_full.rows in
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
      let n_live = List.length live_rows in
      Printf.printf
        "| %6d f / %5d live | %6.0f f/s | %6.1f ms | %6.1f ms | %5.3f ms | %6.1f ms | %5.1f ms / %d B/v / %4.2f ms |\n%!"
        frames n_live
        (float_of_int base_frames /. (t_ingest /. 1000.0))
        t_full t_ckpt_read t_hit t_walk
        t_vreload (if n_live = 0 then 0 else vbytes / n_live) t_vsearch;
      ignore (t_ckpt_save, t_vingest))

let () =
  let max_frames = ref 100_000 in
  let dims = ref 256 in
  Arg.parse
    [
      ("--max-frames", Arg.Set_int max_frames, "N Max frame tier to run (default 100000)");
      ("--dims", Arg.Set_int dims, "D Vector dimensions (default 256)");
    ]
    (fun _ -> ())
    "recollect_scale_bench [--max-frames N] [--dims D]";
  Printf.printf "=== Recollect Scale Benchmark (Local Disk + Checkpoint/Cache + Binary Vector Sidecar) ===\n";
  Printf.printf "| Workload              | Ingest     | Full Fold | Ckpt+100d | RAM Hit  | 4-Turn Walk | Vec Reload / Disk / Search   |\n";
  Printf.printf "|-----------------------|------------|-----------|-----------|----------|-------------|------------------------------|\n%!";
  let tiers =
    [ (10_000, 2_000, 100); (50_000, 10_000, 100); (100_000, 2_000, 100); (100_000, 20_000, 100) ]
    |> List.filter (fun (f, _, _) -> f <= !max_frames)
  in
  List.iter
    (fun (frames, entities, delta) -> with_temp_dir (bench_scale ~frames ~entities ~delta ~dims:!dims))
    tiers
