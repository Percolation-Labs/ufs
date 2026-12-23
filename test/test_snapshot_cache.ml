(* Unit, parity, fallback, and HTTP integration tests for Snapshot_cache and
   checkpoint-accelerated HTTP views. *)

open Recollect
open Http_json

let ok = function Ok x -> x | Error e -> failwith e
let check cond msg = if not cond then failwith ("FAIL: " ^ msg)

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> failwith ("missing string " ^ k)
let jbool k j = match jfield k j with Some (JBool b) -> b | _ -> failwith ("missing bool " ^ k)

let with_temp_dir f =
  let dir = Filename.temp_file "ufs-snap-cache-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let rec rm p =
    if Sys.file_exists p then
      if Sys.is_directory p then (Array.iter (fun n -> rm (Filename.concat p n)) (Sys.readdir p); Unix.rmdir p)
      else Unix.unlink p
  in
  Fun.protect ~finally:(fun () -> rm dir) (fun () -> f dir)

let append store ~id ~valid_from ?valid_to ~entity_type ~key ?(kind = Frame.Live) ?(refs = []) payload =
  let input : Disk_store.append_input =
    {
      request_id = id; commit_ts_ms = valid_from; valid_from_ms = valid_from;
      valid_to_ms = valid_to; entity_type; key; kind; schema = "cache.test@1";
      author = "tester"; basis = []; refs; payload; expected_rev = None; expected_lsn = None;
    }
  in
  match Disk_store.append store input with
  | Disk_store.Committed r -> r.lsn
  | _ -> failwith ("append failed: " ^ id)

let ref_to ?rev kind target_type target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = "main"; target_type; target_key; target_rev = rev }

let full_fold store ~known_at ~valid_at ~retraction_policy =
  let st = Disk_store.stats store in
  Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream) ~known_at ~valid_at
    ~retraction_policy (Disk_store.frames_at store ~valid_at)

let http_get ~cache store path query =
  let req : Http_server.request = { meth = "GET"; path; query; headers = []; body = "" } in
  let resp = Http_server.handle_request ~cache store req in
  (resp.status, ok (Json_parser.parse resp.body))

let run_suite dir =
  let store = ok (Disk_store.open_store ~dir ~stream:"main" ()) in
  Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let l1 = append store ~id:"p1" ~valid_from:1000L ~entity_type:"pkg" ~key:"tls" "{\"v\":1}" in
      ignore (append store ~id:"s1" ~valid_from:1000L ~entity_type:"svc" ~key:"api"
                ~refs:[ ref_to ~rev:1L "depends_on" "pkg" "tls" ] "{\"env\":\"prod\"}");
      let l_claim = append store ~id:"c1" ~valid_from:1000L ~entity_type:"claim" ~key:"lead-1" "{\"open\":true}" in
      let k_base = (Disk_store.stats store).committed_lsn in

      (* 1. Cold full fold -> exact RAM cache hit on repeat *)
      let cache = Snapshot_cache.create ~max_entries:4 () in
      let r1 = Snapshot_cache.get cache store ~known_at:k_base ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (r1.source = Snapshot_cache.Full_fold) "initial cold read uses Full_fold";
      let r2 = Snapshot_cache.get cache store ~known_at:k_base ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (r2.source = Snapshot_cache.Cache_hit) "repeat read hits RAM cache";
      check (r1.snapshot.canonical_hash = r2.snapshot.canonical_hash) "exact hash parity on cache hit";

      (* 2. Append delta -> incremental RAM delta advance with exact parity *)
      ignore (append store ~id:"p2" ~valid_from:2000L ~entity_type:"pkg" ~key:"tls" "{\"v\":2}");
      let k_delta = (Disk_store.stats store).committed_lsn in
      let r3 = Snapshot_cache.get cache store ~known_at:k_delta ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let ref_delta = full_fold store ~known_at:k_delta ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (r3.source = Snapshot_cache.Delta_cache && r3.base_lsn = Some k_base) "delta advance uses Delta_cache";
      check (r3.snapshot.canonical_hash = ref_delta.canonical_hash) "delta advance matches full fold hash";

      (* 3. Durable Checkpoint auto-resume on fresh cold cache + delta *)
      ignore (ok (Checkpoint.save ~dir store));
      ignore (append store ~id:"s2" ~valid_from:2500L ~entity_type:"svc" ~key:"edge"
                ~refs:[ ref_to "calls" "svc" "api" ] "{\"env\":\"prod\"}");
      let k_post_ckpt = (Disk_store.stats store).committed_lsn in
      let cold_cache = Snapshot_cache.create ~max_entries:4 () in
      let r4 = Snapshot_cache.get cold_cache store ~known_at:k_post_ckpt ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let ref_post = full_fold store ~known_at:k_post_ckpt ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (r4.source = Snapshot_cache.Checkpoint && r4.base_lsn = Some k_delta) "cold cache resumes from durable Checkpoint";
      check (r4.snapshot.canonical_hash = ref_post.canonical_hash) "checkpoint resume matches full fold hash";

      (* 4. Pre-checkpoint retraction triggers clean Full_fold fallback *)
      ignore (append store ~id:"ret1" ~valid_from:1000L ~entity_type:"claim" ~key:"lead-1" ~kind:(Frame.Retract l_claim) "");
      let k_ret = (Disk_store.stats store).committed_lsn in
      let r5 = Snapshot_cache.get cold_cache store ~known_at:k_ret ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let ref_ret = full_fold store ~known_at:k_ret ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (r5.source = Snapshot_cache.Full_fold) "pre-checkpoint retraction falls back to Full_fold";
      check (r5.snapshot.canonical_hash = ref_ret.canonical_hash) "retraction fallback matches full fold hash";

      (* 5. Future known_at > committed_lsn is never poisoned in cache *)
      let k_future = Int64.add k_ret 100L in
      let rf1 = Snapshot_cache.get cold_cache store ~known_at:k_future ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let ref_fut1 = full_fold store ~known_at:k_future ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (rf1.snapshot.canonical_hash = ref_fut1.canonical_hash) "future known_at matches full fold";
      ignore (append store ~id:"p3" ~valid_from:3000L ~entity_type:"pkg" ~key:"zstd" "{\"v\":1}");
      let rf2 = Snapshot_cache.get cold_cache store ~known_at:k_future ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let ref_fut2 = full_fold store ~known_at:k_future ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      check (rf2.snapshot.canonical_hash = ref_fut2.canonical_hash) "future known_at reflects subsequent commit";

      (* 6. HTTP views share cache across /v1/reconstruct, /v1/catalog, /v1/graph *)
      let http_cache = Snapshot_cache.create ~max_entries:8 () in
      let st_r1, j_r1 = http_get ~cache:http_cache store "/v1/reconstruct" [] in
      check (st_r1 = 200) "HTTP /v1/reconstruct 200";
      let st_r2, j_r2 = http_get ~cache:http_cache store "/v1/reconstruct" [] in
      check (st_r2 = 200 && jstr "cache_source" j_r2 = "cache_hit" && not (jbool "checkpoint_used" j_r2))
        "2nd HTTP /v1/reconstruct returns cache_source=cache_hit";
      let st_cat, j_cat = http_get ~cache:http_cache store "/v1/catalog" [] in
      let st_g, j_g = http_get ~cache:http_cache store "/v1/graph" [ ("type", "svc"); ("key", "api"); ("direction", "both") ] in
      check (st_cat = 200 && st_g = 200 && jstr "canonical_hash" j_cat = jstr "canonical_hash" j_r1)
        "HTTP /v1/catalog and /v1/graph share cached head snapshot";
      check (jstr "canonical_hash" j_g = jstr "canonical_hash" j_r1) "graph hash matches reconstruct";
      let cst = Snapshot_cache.stats http_cache in
      check (cst.hits >= 3) "shared HTTP cache served >=3 O(1) hits across walk endpoints";
      (* 7. Walk_index bit-for-bit parity with uncached Graph_walk across catalog, search, expand *)
      let k_final = (Disk_store.stats store).committed_lsn in
      let wr = Snapshot_cache.get_walk http_cache store ~known_at:k_final ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let snap_f = Walk_index.snapshot wr.walk in
      check (Walk_index.catalog wr.walk = Graph_walk.catalog snap_f) "Walk_index.catalog matches Graph_walk.catalog";
      check (Walk_index.search ~query:"prod" wr.walk = Graph_walk.search ~query:"prod" snap_f) "Walk_index.search matches Graph_walk.search";
      check (Walk_index.expand ~direction:Graph_walk.Both ~start_type:"svc" ~start_key:"api" ~max_depth:2 wr.walk
             = Graph_walk.expand ~direction:Graph_walk.Both ~start_type:"svc" ~start_key:"api" ~max_depth:2 snap_f)
        "Walk_index.expand matches Graph_walk.expand (nodes, edges, ref_observations)";
      check (Walk_index.expand ~direction:Graph_walk.Both ~start_type:"svc" ~start_key:"missing-key" ~max_depth:1 wr.walk
             = Graph_walk.expand ~direction:Graph_walk.Both ~start_type:"svc" ~start_key:"missing-key" ~max_depth:1 snap_f)
        "Walk_index.expand matches Graph_walk.expand on missing seed";
      ignore l1;
      Printf.printf "  [PASS] Snapshot_cache & Walk_index: exact hits, RAM delta, Checkpoint resume, retraction fallback, future safety & Walk_index parity\n%!")

let () =
  Printf.printf "=== Snapshot Cache & Checkpoint-Accelerated HTTP Views Suite ===\n%!";
  with_temp_dir run_suite;
  Printf.printf "ALL SNAPSHOT CACHE TESTS PASSED.\n%!"
