(* Supply-chain & CVE provenance event generator + concurrent Kafka-style
   batched firehose driver. Produces both a deterministic bitemporal story
   (with exact T1/T2/T3 landmarks) and high-throughput batched load with
   configurable duplicates, retroactive corrections, and retractions. *)

open Recollect
open Http_json

type landmarks = {
  t1_release_lsn : int64;
  t2_cve_lsn : int64;
  t3_retracted_lsn : int64;
  fp_advisory_lsn : int64;
}

type ingest_stats = {
  total_events_sent : int;
  unique_events : int;
  committed : int;
  deduplicated : int;
  retries_503 : int;
  batches : int;
  elapsed_s : float;
  events_per_sec : float;
  batch_p50_ms : float;
  batch_p95_ms : float;
  batch_p99_ms : float;
  final_lsn : int64;
}

let ref_json ?target_rev ~edge_kind ~target_type ~target_key () =
  let base =
    [
      ("edge_kind", JString edge_kind);
      ("target_type", JString target_type);
      ("target_key", JString target_key);
    ]
  in
  JObject
    (match target_rev with Some r -> base @ [ ("target_rev", JInt r) ] | None -> base)

let event_json ~rid ~entity_type ~key ~valid_from_ms ?valid_to_ms ?(kind = "live")
    ?retract_lsn ?(refs = []) ~payload () =
  let fields =
    [
      ("request_id", JString rid);
      ("schema", JString "supply_chain.graph:v1@1");
      ("author", JString "graph-bench:v1");
      ("entity_type", JString entity_type);
      ("key", JString key);
      ("valid_from_ms", JInt valid_from_ms);
      ("kind", JString kind);
      ("payload", JString payload);
      ("refs", JArray refs);
    ]
  in
  let fields =
    match valid_to_ms with Some vt -> fields @ [ ("valid_to_ms", JInt vt) ] | None -> fields
  in
  let fields =
    match retract_lsn with Some l -> fields @ [ ("retract_lsn", JInt l) ] | None -> fields
  in
  JObject fields

let post_one ?token ~endpoints ev =
  let body = json_to_string ev in
  match Bench_http.call_retry ?token ~endpoints ~meth:"POST" ~path:"/v1/append" ~body () with
  | Error e -> failwith ("append failed: " ^ e)
  | Ok (200, resp, _) -> (
      match Bench_http.jparse resp with
      | Ok j -> Option.value (Bench_http.jint "lsn" j) ~default:0L
      | Error e -> failwith ("bad append json: " ^ e))
  | Ok (c, resp, _) -> failwith (Printf.sprintf "append HTTP %d: %s" c resp)

let run_scenario_story ?token ~endpoints () : landmarks =
  let send ev = post_one ?token ~endpoints ev in
  (* Phase A1: Baseline dependency DAG at valid_from_ms = 1000 *)
  ignore (send (event_json ~rid:"story-pkg-tls-1" ~entity_type:"package" ~key:"pkg-tls"
    ~valid_from_ms:1000L ~payload:{|{"version":"1.0.0","tier":"crypto"}|} ()));
  ignore (send (event_json ~rid:"story-pkg-http-1" ~entity_type:"package" ~key:"pkg-http"
    ~valid_from_ms:1000L
    ~refs:[ ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:"pkg-tls" ~target_rev:1L () ]
    ~payload:{|{"version":"2.1.0"}|} ()));
  ignore (send (event_json ~rid:"story-pkg-auth-1" ~entity_type:"package" ~key:"pkg-auth"
    ~valid_from_ms:1000L
    ~refs:[ ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:"pkg-tls" ~target_rev:1L () ]
    ~payload:{|{"version":"3.0.0"}|} ()));
  ignore (send (event_json ~rid:"story-svc-checkout-1" ~entity_type:"service" ~key:"svc-checkout"
    ~valid_from_ms:1000L
    ~refs:[ ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:"pkg-http" ~target_rev:1L () ]
    ~payload:{|{"owner":"payments","env":"prod"}|} ()));
  ignore (send (event_json ~rid:"story-svc-billing-1" ~entity_type:"service" ~key:"svc-billing"
    ~valid_from_ms:1000L
    ~refs:[ ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:"pkg-tls" ~target_rev:1L () ]
    ~payload:{|{"owner":"finance","env":"prod"}|} ()));
  let t1_release_lsn =
    send (event_json ~rid:"story-svc-gateway-1" ~entity_type:"service" ~key:"svc-gateway"
      ~valid_from_ms:1000L
      ~refs:[ ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:"pkg-auth" ~target_rev:1L () ]
      ~payload:{|{"owner":"edge","env":"prod"}|} ())
  in
  (* Phase A2: Retroactive CVE backdated to valid_from_ms=1200 + false positive + pkg-tls rev 2 *)
  ignore (send (event_json ~rid:"story-cve-real" ~entity_type:"advisory" ~key:"adv-cve-2026-0001"
    ~valid_from_ms:1200L
    ~refs:[ ref_json ~edge_kind:"affects" ~target_type:"package" ~target_key:"pkg-tls" () ]
    ~payload:{|{"severity":"critical","summary":"TLS parser heap read"}|} ()));
  let fp_advisory_lsn =
    send (event_json ~rid:"story-cve-fp" ~entity_type:"advisory" ~key:"adv-cve-2026-fp"
      ~valid_from_ms:1200L
      ~refs:[ ref_json ~edge_kind:"affects" ~target_type:"package" ~target_key:"pkg-http" () ]
      ~payload:{|{"severity":"high","summary":"false positive scanner hit"}|} ())
  in
  ignore (send (event_json ~rid:"story-audit-ticket" ~entity_type:"claim" ~key:"audit-ticket-1"
    ~valid_from_ms:1300L
    ~refs:[ ref_json ~edge_kind:"cites" ~target_type:"advisory" ~target_key:"adv-cve-2026-fp" () ]
    ~payload:{|{"status":"investigating"}|} ()));
  let t2_cve_lsn =
    send (event_json ~rid:"story-pkg-tls-2" ~entity_type:"package" ~key:"pkg-tls"
      ~valid_from_ms:2000L ~payload:{|{"version":"1.0.1-patched","tier":"crypto"}|} ())
  in
  (* Phase A3: Retract false-positive advisory so audit-ticket-1 flags Retracted *)
  let t3_retracted_lsn =
    send (event_json ~rid:"story-retract-fp" ~entity_type:"advisory" ~key:"adv-cve-2026-fp"
      ~valid_from_ms:1200L ~kind:"retract" ~retract_lsn:fp_advisory_lsn
      ~payload:{|{"reason":"confirmed false positive"}|} ())
  in
  { t1_release_lsn; t2_cve_lsn; t3_retracted_lsn; fp_advisory_lsn }

let make_firehose_event ~seed_tag ~idx ~n_pkgs ~n_svcs ~retro_pct =
  let rng = (idx * 1103515245 + 12345) land 0x7fffffff in
  let bucket = idx mod 10 in
  let valid_from_ms =
    if rng mod 100 < retro_pct then Int64.of_int (1000 + (rng mod 900))
    else Int64.of_int (3000 + idx)
  in
  let rid = Printf.sprintf "fh-%s-%d" seed_tag idx in
  if bucket < 4 then
    let p = rng mod n_pkgs in
    event_json ~rid ~entity_type:"package" ~key:(Printf.sprintf "pkg-%03d" p) ~valid_from_ms
      ~payload:(Printf.sprintf {|{"version":"1.%d.0","seq":%d}|} (idx mod 50) idx) ()
  else if bucket < 8 then
    let s = rng mod n_svcs and p1 = rng mod n_pkgs and p2 = (rng / 7) mod n_pkgs in
    let refs =
      if p1 = p2 then [ ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:(Printf.sprintf "pkg-%03d" p1) () ]
      else
        [
          ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:(Printf.sprintf "pkg-%03d" p1) ();
          ref_json ~edge_kind:"depends_on" ~target_type:"package" ~target_key:(Printf.sprintf "pkg-%03d" p2) ();
        ]
    in
    event_json ~rid ~entity_type:"service" ~key:(Printf.sprintf "svc-%03d" s) ~valid_from_ms ~refs
      ~payload:(Printf.sprintf {|{"deploy":%d,"region":"us-east-%d"}|} idx (1 + (rng mod 3))) ()
  else
    let a = rng mod max 8 (n_pkgs / 2) and p = rng mod n_pkgs in
    event_json ~rid ~entity_type:"advisory" ~key:(Printf.sprintf "adv-%03d" a) ~valid_from_ms
      ~refs:[ ref_json ~edge_kind:"affects" ~target_type:"package" ~target_key:(Printf.sprintf "pkg-%03d" p) () ]
      ~payload:(Printf.sprintf {|{"severity":"medium","seq":%d}|} idx) ()

let run_firehose ?token ~endpoints ~events ~batch_size ~workers ~dup_pct ~retro_pct ~seed () :
    ingest_stats =
  let seed_tag = Printf.sprintf "s%d" seed in
  let n_pkgs = max 20 (min 120 (events / 20)) and n_svcs = max 12 (min 80 (events / 30)) in
  let batch_size = max 1 batch_size and workers = max 1 workers in
  let all_batches = Queue.create () in
  let unique_count = ref 0 and sent_count = ref 0 in
  let idx = ref 0 in
  while !idx < events do
    let cur = ref [] and k = ref 0 in
    while !k < batch_size && !idx < events do
      let i = !idx in
      incr idx;
      let ev = make_firehose_event ~seed_tag ~idx:i ~n_pkgs ~n_svcs ~retro_pct in
      cur := ev :: !cur;
      incr unique_count;
      incr sent_count;
      if dup_pct > 0 && i > 0 && ((i * 37 + seed) mod 100) < dup_pct then (
        let prev = make_firehose_event ~seed_tag ~idx:(i - 1) ~n_pkgs ~n_svcs ~retro_pct in
        cur := prev :: !cur;
        incr sent_count);
      incr k
    done;
    Queue.push (JObject [ ("events", JArray (List.rev !cur)) ]) all_batches
  done;
  let total_batches = Queue.length all_batches in
  let mu = Mutex.create () in
  let committed = ref 0 and dedup = ref 0 and retries_503 = ref 0 and final_lsn = ref 0L in
  let latencies = ref [] and errors = ref [] in
  let t0 = Unix.gettimeofday () in
  let worker () =
    let rec loop () =
      Mutex.lock mu;
      let next = if Queue.is_empty all_batches then None else Some (Queue.pop all_batches) in
      Mutex.unlock mu;
      match next with
      | None -> ()
      | Some payload ->
          let body = json_to_string payload in
          let bt0 = Unix.gettimeofday () in
          let res = Bench_http.call_retry ?token ~endpoints ~meth:"POST" ~path:"/v1/append-batch" ~body () in
          let ms = (Unix.gettimeofday () -. bt0) *. 1000.0 in
          Mutex.lock mu;
          (match res with
          | Ok (200, rb, r503) -> (
              retries_503 := !retries_503 + r503;
              latencies := ms :: !latencies;
              match Bench_http.jparse rb with
              | Ok j ->
                  committed := !committed + Int64.to_int (Option.value (Bench_http.jint "committed" j) ~default:0L);
                  dedup := !dedup + Int64.to_int (Option.value (Bench_http.jint "deduplicated" j) ~default:0L);
                  let l = Option.value (Bench_http.jint "committed_lsn" j) ~default:0L in
                  if l > !final_lsn then final_lsn := l
              | Error e -> errors := e :: !errors)
          | Ok (c, rb, _) -> errors := Printf.sprintf "HTTP %d: %s" c rb :: !errors
          | Error e -> errors := e :: !errors);
          Mutex.unlock mu;
          loop ()
    in
    loop ()
  in
  let threads = List.init workers (fun _ -> Thread.create worker ()) in
  List.iter Thread.join threads;
  let elapsed_s = max 0.001 (Unix.gettimeofday () -. t0) in
  if !errors <> [] then failwith ("firehose errors: " ^ String.concat "; " (List.rev !errors));
  let lats = Array.of_list !latencies in
  Array.sort Float.compare lats;
  {
    total_events_sent = !sent_count;
    unique_events = !unique_count;
    committed = !committed;
    deduplicated = !dedup;
    retries_503 = !retries_503;
    batches = total_batches;
    elapsed_s;
    events_per_sec = float_of_int !committed /. elapsed_s;
    batch_p50_ms = Bench_http.percentile lats 0.50;
    batch_p95_ms = Bench_http.percentile lats 0.95;
    batch_p99_ms = Bench_http.percentile lats 0.99;
    final_lsn = !final_lsn;
  }
