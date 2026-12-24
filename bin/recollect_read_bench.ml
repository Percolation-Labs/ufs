(* Extreme read-time scale benchmark for UFS:
   Deep graph walks, hub fanout + drift, 8-thread concurrent read QPS,
   keyword/field search, high-cardinality semantic joins, stored-edge &
   pure-semantic graph expansion, and pre-filtered vector search at 50K-500K live nodes. *)

open Recollect

let now_ms () = Unix.gettimeofday () *. 1000.0
let ok = function Ok x -> x | Error e -> failwith e

let time_ms f =
  let t0 = now_ms () in
  let r = f () in
  (now_ms () -. t0, r)

let bench_iters n f =
  let arr = Array.make n 0.0 in
  for i = 0 to n - 1 do
    let dt, _ = time_ms f in
    arr.(i) <- dt
  done;
  Array.sort Float.compare arr;
  let p50 = arr.(n / 2) in
  let p95 = arr.(min (n - 1) ((n * 95) / 100)) in
  (p50, p95)

let make_vec dims seed =
  Array.init dims (fun i -> float_of_int (((seed * 31) + (i * 17)) mod 997 - 498) /. 500.0)

let with_temp_dir f =
  let dir = Filename.temp_file "ufs-read-bench-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let rec rm p =
    if Sys.file_exists p then
      if Sys.is_directory p then (Array.iter (fun n -> rm (Filename.concat p n)) (Sys.readdir p); Unix.rmdir p)
      else Unix.unlink p
  in
  Fun.protect ~finally:(fun () -> rm dir) (fun () -> f dir)

let domains = [| "payments"; "identity"; "analytics"; "logistics"; "search"; "billing"; "media"; "messaging"; "fraud"; "ledger" |]
let tiers = [| "platinum"; "gold"; "silver"; "bronze" |]

let build_graph_store ~nodes ~dims dir =
  let store = ok (Disk_store.open_store ~dir ~stream:"readbench" ~max_retry_entries:2048 ()) in
  let mk ~id ~ts ~et ~key ?(refs = []) payload : Disk_store.append_input =
    { request_id = id; commit_ts_ms = ts; valid_from_ms = ts; valid_to_ms = None;
      entity_type = et; key; kind = Frame.Live; schema = "read.bench@1"; author = "bench";
      basis = []; refs; payload; expected_rev = None; expected_lsn = None }
  in
  let r_to ?rev kind tt tk : Frame.ref_edge =
    { edge_kind = kind; target_stream = "readbench"; target_type = tt; target_key = tk; target_rev = rev }
  in
  (* 20 compliance policies targeting distinct domain+cluster combinations *)
  let policies =
    List.init 20 (fun i ->
        let dom = domains.(i mod Array.length domains) in
        let cl = i * 7 in
        mk ~id:(Printf.sprintf "pol-%d" i) ~ts:1000L ~et:"policy" ~key:(Printf.sprintf "pol-%02d" i)
          (Printf.sprintf {|{"domain":"%s","tier":"platinum","rule":"govern %s cluster-%d regulated cardholder data"}|} dom dom cl))
  in
  ignore (Disk_store.append_batch store policies);
  (* 5-hop chain + 500-degree hub with pinned refs (half drifted to rev 2!) *)
  let chain =
    [
      mk ~id:"h-0" ~ts:1001L ~et:"package" ~key:"core-crypto" {|{"domain":"payments","tier":"platinum","summary":"core crypto tls kernel"}|};
      mk ~id:"c-0" ~ts:1002L ~et:"service" ~key:"hop-0" ~refs:[ r_to "calls" "service" "hop-1"; r_to ~rev:1L "depends_on" "package" "core-crypto" ] {|{"domain":"payments","cluster":"cluster-0","summary":"hop-0 ingress payments regulated cardholder"}|};
      mk ~id:"c-1" ~ts:1003L ~et:"service" ~key:"hop-1" ~refs:[ r_to "calls" "service" "hop-2" ] {|{"domain":"payments","cluster":"cluster-0","summary":"hop-1 auth payments regulated cardholder"}|};
      mk ~id:"c-2" ~ts:1004L ~et:"service" ~key:"hop-2" ~refs:[ r_to "calls" "service" "hop-3" ] {|{"domain":"payments","cluster":"cluster-0","summary":"hop-2 checkout payments regulated cardholder"}|};
      mk ~id:"c-3" ~ts:1005L ~et:"service" ~key:"hop-3" ~refs:[ r_to "calls" "service" "hop-4" ] {|{"domain":"payments","cluster":"cluster-0","summary":"hop-3 ledger payments regulated cardholder"}|};
      mk ~id:"c-4" ~ts:1006L ~et:"service" ~key:"hop-4" ~refs:[ r_to "calls" "service" "hop-5" ] {|{"domain":"payments","cluster":"cluster-0","summary":"hop-4 settlement payments regulated cardholder"}|};
      mk ~id:"c-5" ~ts:1007L ~et:"service" ~key:"hop-5" {|{"domain":"payments","cluster":"cluster-0","summary":"hop-5 archive payments regulated cardholder"}|};
    ]
  in
  ignore (Disk_store.append_batch store chain);
  (* Bulk N live entities: 20% packages, 10% advisories, 70% services (~1.5-2 edges/node) *)
  let batch_sz = 1000 in
  let rec loop i =
    if i >= nodes then ()
    else
      let n = min batch_sz (nodes - i) in
      let batch =
        List.init n (fun j ->
            let idx = i + j in
            let dom = domains.(idx mod Array.length domains) in
            let tier = tiers.(idx mod Array.length tiers) in
            let cl = idx mod 500 in
            let et = if idx mod 10 = 0 || idx mod 10 = 5 then "package" else if idx mod 10 = 1 then "advisory" else "service" in
            let refs =
              if et = "service" then
                let p_key = Printf.sprintf "n-%d" ((idx / 10) * 10) in
                let next_s = Printf.sprintf "n-%d" ((idx + 1) mod nodes) in
                let hub_ref = if idx < 500 then [ r_to ~rev:1L "depends_on" "package" "core-crypto" ] else [] in
                r_to "depends_on" "package" p_key :: r_to "calls" "service" next_s :: hub_ref
              else []
            in
            let extra = if idx mod 500 = 42 then " rare-needle-token cardholder" else "" in
            mk ~id:(Printf.sprintf "n-%d" idx) ~ts:(Int64.of_int (2000 + idx)) ~et ~key:(Printf.sprintf "n-%d" idx) ~refs
              (Printf.sprintf {|{"domain":"%s","tier":"%s","cluster":"cluster-%d","summary":"%s service cluster-%d%s"}|} dom tier cl dom cl extra))
      in
      ignore (Disk_store.append_batch store batch);
      loop (i + n)
  in
  loop 0;
  (* Mutate core-crypto to rev 2 so all 500 pinned hub refs produce Changed drift observations! *)
  ignore (Disk_store.append store (mk ~id:"h-0-v2" ~ts:9000000L ~et:"package" ~key:"core-crypto"
            {|{"domain":"payments","tier":"platinum","summary":"core crypto tls kernel patched v2"}|}));
  let st = Disk_store.stats store in
  let cache = Snapshot_cache.create ~max_entries:8 ~incremental_index:true () in
  let t_fold, snap_res =
    time_ms (fun () ->
        Snapshot_cache.get cache store ~known_at:st.committed_lsn ~valid_at:Int64.max_int
          ~retraction_policy:Reconstruct.Reappear_earlier)
  in
  let t_wbuild, wres =
    time_ms (fun () ->
        Snapshot_cache.get_walk cache store ~known_at:st.committed_lsn ~valid_at:Int64.max_int
          ~retraction_policy:Reconstruct.Reappear_earlier)
  in
  let widx = wres.walk in
  let t_cat_cold, cat = time_ms (fun () -> Walk_index.catalog widx) in
  let t_cat_warm, _ = time_ms (fun () -> Walk_index.catalog widx) in

  (* Graph walks *)
  let g1_p50, g1_p95 = bench_iters 200 (fun () -> Walk_index.expand ~direction:Graph_walk.Out widx ~start_type:"service" ~start_key:"hop-0" ~max_depth:1) in
  let g5_p50, g5_p95 = bench_iters 200 (fun () -> Walk_index.expand ~direction:Graph_walk.Out widx ~start_type:"service" ~start_key:"hop-0" ~max_depth:5) in
  let hub50_p50, hub50_p95 = bench_iters 50 (fun () -> Walk_index.expand ~direction:Graph_walk.In ~limit:50 widx ~start_type:"package" ~start_key:"core-crypto" ~max_depth:1) in
  let hub500_p50, hub500_p95 = bench_iters 20 (fun () -> Walk_index.expand ~direction:Graph_walk.In ~limit:500 widx ~start_type:"package" ~start_key:"core-crypto" ~max_depth:1) in

  (* 8-thread concurrent graph walk QPS *)
  let t_conc0 = now_ms () in
  let n_threads = 8 and per_thread = 500 in
  let ths =
    Array.init n_threads (fun tid ->
        Thread.create
          (fun () ->
            for k = 0 to per_thread - 1 do
              let key = Printf.sprintf "n-%d" (((tid * 1009) + (k * 37)) mod nodes) in
              ignore (Walk_index.expand ~direction:Graph_walk.Out ~limit:20 widx ~start_type:"service" ~start_key:key ~max_depth:2)
            done)
          ())
  in
  Array.iter Thread.join ths;
  let conc_ms = now_ms () -. t_conc0 in
  let conc_qps = float_of_int (n_threads * per_thread) /. (conc_ms /. 1000.0) in

  (* Keyword & field searches *)
  let kw_cold, kw_res = time_ms (fun () -> Walk_index.search ~query:"rare-needle-token cardholder" ~limit:20 widx) in
  let kw_p50, kw_p95 = bench_iters 20 (fun () -> Walk_index.search ~query:"rare-needle-token cardholder" ~limit:20 widx) in
  let kwt_p50, kwt_p95 = bench_iters 20 (fun () -> Walk_index.search ~entity_type:"service" ~query:"cluster-42" ~limit:20 widx) in
  let fld_p50, fld_p95 = bench_iters 5 (fun () -> Walk_index.search ~entity_type:"service" ~field:"tier" ~value:"platinum" ~limit:20 widx) in

  (* Semantic Join: 20 policies x ALL services (high-cardinality!) *)
  let jreq ~thresh : Semantic_join.join_request =
    {
      left = { entity_type = Some "policy"; field = None; value = None; query = None; keys = [] };
      right = { entity_type = Some "service"; field = None; value = None; query = None; keys = [] };
      criterion = "policy governs service domain and regulated cardholder data";
      candidate_threshold = Some thresh;
      budget = { max_judgements = 64; max_frontier = 20; max_rounds = 1; max_candidates_per_row = 16 };
      judge = Semantic_judge.Lexical { min_probability = 0.25 };
      known_at = st.committed_lsn; valid_at = Int64.max_int; include_payload = false;
    }
  in
  let sj_cold, sj_r = time_ms (fun () -> ok (Semantic_join.run_join widx (jreq ~thresh:0.35))) in
  let sj_p50, sj_p95 = bench_iters 10 (fun () -> ok (Semantic_join.run_join widx (jreq ~thresh:0.35))) in

  (* Semantic Expand Mode A: stored edges + 20 policies across 3 waves *)
  let ereq_edges : Semantic_expand.expand_request =
    {
      seed = { entity_type = None; field = None; value = None; query = None; keys = [ { entity_type = "service"; key = "hop-0" } ] };
      deferred_in = []; visited_in = [];
      policies = Some { entity_type = Some "policy"; field = None; value = None; query = None; keys = [] };
      target_type = Some "service";
      criterion = "payments regulated cardholder propagation";
      use_stored_edges = true; direction = Graph_walk.Out; edge_kinds = [ "calls" ];
      candidate_threshold = None; confirm_long_paths = true;
      budget = { max_judgements = 128; max_frontier = 8; max_rounds = 3; max_candidates_per_row = 16 };
      judge = Semantic_judge.Lexical { min_probability = 0.2 };
      known_at = st.committed_lsn; valid_at = Int64.max_int; include_payload = false;
    }
  in
  let se_edge_p50, se_edge_p95 = bench_iters 10 (fun () -> ok (Semantic_expand.run_expand widx ereq_edges)) in

  (* Semantic Expand Mode B: PURE semantic discovery (use_stored_edges=false, candidate_threshold=0.4) *)
  let ereq_sem : Semantic_expand.expand_request =
    { ereq_edges with
      policies = None; use_stored_edges = false; candidate_threshold = Some 0.40;
      budget = { max_judgements = 64; max_frontier = 4; max_rounds = 2; max_candidates_per_row = 8 } }
  in
  let se_sem_cold, se_sem_r = time_ms (fun () -> ok (Semantic_expand.run_expand widx ereq_sem)) in
  let se_sem_p50, se_sem_p95 = bench_iters 5 (fun () -> ok (Semantic_expand.run_expand widx ereq_sem)) in

  (* Parallel cold rebuild timing + incremental +200-frame live delta refresh *)
  let rows_arr = Array.of_list snap_res.snapshot.rows in
  let t_ti_1d, _ = time_ms (fun () -> Walk_text_index.create ~domains:1 rows_arr) in
  let t_ti_8d, _ = time_ms (fun () -> Walk_text_index.create ~domains:8 rows_arr) in
  let delta_inps = List.init 200 (fun j ->
      mk ~id:(Printf.sprintf "delta-%d" j) ~ts:(Int64.of_int (9_500_000 + j)) ~et:"service"
        ~key:(Printf.sprintf "delta-svc-%d" j) ~refs:[ r_to "calls" "service" "hop-0" ]
        (Printf.sprintf {|{"domain":"payments","tier":"platinum","cluster":"cluster-42","summary":"live delta needle-%d cardholder"}|} j)) in
  ignore (Disk_store.append_batch store delta_inps);
  let lsn2 = (Disk_store.stats store).committed_lsn in
  let t_inc_delta, wres2 = time_ms (fun () ->
      Snapshot_cache.get_walk cache store ~known_at:lsn2 ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier) in
  let t_inc_kw, inc_kw = time_ms (fun () -> Walk_index.search ~query:"needle-42" ~limit:10 wres2.walk) in

  (* Vector pre-filtered search: Exact vs Opt-In Coarse Binary IVF *)
  let live_rows = snap_res.snapshot.rows in
  let vecs = Vector_index.create () in
  let vecs_ivf = Vector_index.create ~ivf_nlist:256 ~ivf_nprobe:24 () in
  let entries =
    List.mapi (fun i (r : Reconstruct.rel_row) ->
        ({ Vector_index.stream = r.stream; entity_type = r.entity_type; key = r.key;
           rev = r.rev; lsn = r.lsn; field = "summary"; vector = make_vec dims (i + 1) } : Vector_index.entry_input))
      live_rows
  in
  ignore (ok (Vector_index.upsert_batch vecs ~model_id:"bench@256" ~dims ~indexed_up_to_lsn:st.committed_lsn entries));
  ignore (ok (Vector_index.upsert_batch vecs_ivf ~model_id:"bench@256" ~dims ~indexed_up_to_lsn:st.committed_lsn entries));
  let qv = make_vec dims 77 in
  let sub10 = List.filteri (fun i _ -> i mod 10 = 0) live_rows in
  let sub1 = List.filteri (fun i _ -> i mod 100 = 0) live_rows in
  let _, ex_res = time_ms (fun () -> ok (Vector_index.search_rows vecs ~model_id:"bench@256" ~query_vector:qv ~k:10 live_rows)) in
  let t_ivf_cold, ivf_res = time_ms (fun () -> ok (Vector_index.search_rows vecs_ivf ~model_id:"bench@256" ~query_vector:qv ~k:10 live_rows)) in
  let v100_p50, v100_p95 = bench_iters 5 (fun () -> ok (Vector_index.search_rows vecs ~model_id:"bench@256" ~query_vector:qv ~k:10 live_rows)) in
  let ivf100_p50, ivf100_p95 = bench_iters 10 (fun () -> ok (Vector_index.search_rows vecs_ivf ~model_id:"bench@256" ~query_vector:qv ~k:10 live_rows)) in
  let v10_p50, v10_p95 = bench_iters 10 (fun () -> ok (Vector_index.search_rows vecs ~model_id:"bench@256" ~query_vector:qv ~k:10 sub10)) in
  let ivf10_p50, ivf10_p95 = bench_iters 10 (fun () -> ok (Vector_index.search_rows vecs_ivf ~model_id:"bench@256" ~query_vector:qv ~k:10 sub10)) in
  let v1_p50, v1_p95 = bench_iters 20 (fun () -> ok (Vector_index.search_rows vecs ~model_id:"bench@256" ~query_vector:qv ~k:10 sub1)) in
  let top1_ok = (List.hd ex_res.hits).row.key = (List.hd ivf_res.hits).row.key in

  Printf.printf "\n=== Tier: %d live nodes, %d edges (full_fold=%.1fms, walk_build=%.1fms, cat_cold=%.1fms, cat_warm=%.3fms) ===\n"
    cat.node_count cat.edge_count t_fold t_wbuild t_cat_cold t_cat_warm;
  Printf.printf "  Index rebuild: 1D=%.1fms -> 8D=%.1fms (%.2fx) | +200 live delta=%.2fms (%s) | post-delta kw=%.2fms (hits=%d)\n"
    t_ti_1d t_ti_8d (t_ti_1d /. max 0.1 t_ti_8d) t_inc_delta (Snapshot_cache.source_to_string wres2.source) t_inc_kw inc_kw.total_matches;
  Printf.printf "  Graph walk   : 1-hop p50/p95=%.3f/%.3fms | 5-hop=%.3f/%.3fms | hub(50)=%.3f/%.3fms | hub(500+drift)=%.3f/%.3fms | 8T QPS=%.0f/s\n"
    g1_p50 g1_p95 g5_p50 g5_p95 hub50_p50 hub50_p95 hub500_p50 hub500_p95 conc_qps;
  Printf.printf "  Index search : rare_kw cold=%.2fms p50/p95=%.2f/%.2fms (hits=%d) | type+kw=%.2f/%.2fms | unindexed_field=%.2f/%.2fms\n"
    kw_cold kw_p50 kw_p95 kw_res.total_matches kwt_p50 kwt_p95 fld_p50 fld_p95;
  Printf.printf "  Sem join     : 20pol x %dsvc cold=%.2fms p50/p95=%.2f/%.2fms (judged=%d matches=%d)\n"
    (nodes * 7 / 10) sj_cold sj_p50 sj_p95 sj_r.judgements_used (List.length sj_r.matches);
  Printf.printf "  Sem expand   : stored+20pol p50/p95=%.2f/%.2fms | PURE_SEM(no edges) cold=%.2fms p50/p95=%.2f/%.2fms (matches=%d)\n"
    se_edge_p50 se_edge_p95 se_sem_cold se_sem_p50 se_sem_p95 (List.length se_sem_r.matches);
  Printf.printf "  Vector 256d  : Exact 100%%=%.2f/%.2fms 10%%=%.2f/%.2fms 1%%=%.2f/%.2fms | IVF(256/24) build=%.1fms 100%%=%.2f/%.2fms 10%%=%.2f/%.2fms (top1=%b scored=%d/%d)\n%!"
    v100_p50 v100_p95 v10_p50 v10_p95 v1_p50 v1_p95 t_ivf_cold ivf100_p50 ivf100_p95 ivf10_p50 ivf10_p95 top1_ok ivf_res.candidates_scored ex_res.candidates_scored;
  Disk_store.close store

let () =
  let max_nodes = ref 200_000 and dims = ref 256 and only_nodes = ref None in
  Arg.parse
    [ ("--max-nodes", Arg.Set_int max_nodes, "N Max live nodes (default 200000)");
      ("--only", Arg.Int (fun n -> only_nodes := Some n), "N Run only this exact live-node count");
      ("--dims", Arg.Set_int dims, "D Vector dims (default 256)") ]
    (fun _ -> ()) "recollect_read_bench [--max-nodes N] [--only N] [--dims D]";
  match !only_nodes with
  | Some n -> with_temp_dir (build_graph_store ~nodes:n ~dims:!dims)
  | None -> [ 50_000; 200_000; 500_000 ] |> List.filter (fun n -> n <= !max_nodes) |> List.iter (fun n -> with_temp_dir (build_graph_store ~nodes:n ~dims:!dims))
