open Recollect
open Http_json

let ok = function Ok x -> x | Error e -> failwith e
let check cond msg = if not cond then failwith ("FAIL: " ^ msg)

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> failwith ("missing string " ^ k)
let jint k j = match jfield k j with Some (JInt n) -> Int64.to_int n | _ -> failwith ("missing int " ^ k)
let jbool k j = match jfield k j with Some (JBool b) -> b | _ -> failwith ("missing bool " ^ k)
let jarr k j = match jfield k j with Some (JArray xs) -> xs | _ -> failwith ("missing array " ^ k)

let post_json ?auth ?(headers = []) store path body =
  let resp = Http_server.handle_request ?auth store { Http_server.meth = "POST"; path; query = []; headers; body } in
  (resp.status, ok (Json_parser.parse resp.body))

let get_json ?auth store path query =
  let resp = Http_server.handle_request ?auth store { Http_server.meth = "GET"; path; query; headers = []; body = "" } in
  (resp.status, ok (Json_parser.parse resp.body))

let append store ~id ~ts ~entity_type ~key ?(refs = []) payload =
  match
    Disk_store.append store
      { request_id = id; commit_ts_ms = ts; valid_from_ms = ts; valid_to_ms = None;
        entity_type; key; kind = Frame.Live; schema = "sem.test@1"; author = "tester";
        basis = []; refs; payload; expected_rev = None; expected_lsn = None }
  with
  | Disk_store.Committed r -> r.lsn
  | _ -> failwith ("append failed: " ^ id)

let ref_to kind target_type target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = "main"; target_type; target_key; target_rev = None }

let with_temp_store f =
  let dir = Filename.temp_file "ufs-semantic-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let store = ok (Disk_store.open_store ~dir ~stream:"main" ()) in
  Fun.protect
    ~finally:(fun () ->
      Disk_store.close store;
      Array.iter (fun n -> Unix.unlink (Filename.concat dir n)) (Sys.readdir dir);
      Unix.rmdir dir)
    (fun () -> f store)

let test_budget_and_join_sink store =
  ignore (append store ~id:"pol1" ~ts:1000L ~entity_type:"policy" ~key:"pii-encryption"
            {|{"domain":"payments","rule":"encrypt customer pii billing cardholder data at rest"}|});
  ignore (append store ~id:"pol2" ~ts:1000L ~entity_type:"policy" ~key:"static-cache"
            {|{"domain":"cdn","rule":"cache public marketing documentation assets"}|});
  ignore (append store ~id:"svc1" ~ts:1000L ~entity_type:"service" ~key:"payments-api"
            {|{"domain":"payments","summary":"processes customer pii billing cardholder data"}|});
  ignore (append store ~id:"svc2" ~ts:1000L ~entity_type:"service" ~key:"docs-site"
            {|{"domain":"cdn","summary":"serves public marketing documentation assets"}|});

  (* 1. Missing budget and zero budget MUST be rejected with 400 *)
  let st_no_b, _ =
    post_json store "/v1/semantic/join"
      {|{"left":{"entity_type":"policy"},"right":{"entity_type":"service"},"criterion":"policy governs service"}|}
  in
  check (st_no_b = 400) "join without budget -> 400";
  let st_zero, _ =
    post_json store "/v1/semantic/expand"
      {|{"seed":{"entity_type":"service"},"criterion":"depends","budget":{"max_judgements":0}}|}
  in
  check (st_zero = 400) "expand with max_judgements=0 -> 400";

  (* 2. Set projection (policies x services) with durable bitemporal sink *)
  let st, res =
    post_json store "/v1/semantic/join"
      {|{
        "left": {"entity_type": "policy"},
        "right": {"entity_type": "service"},
        "criterion": "policy governs service domain and data",
        "candidate_threshold": 0.15,
        "min_probability": 0.25,
        "budget": {"max_judgements": 16, "max_frontier": 8, "max_candidates_per_row": 8},
        "sink": {"entity_type": "policy_binding", "left_edge_kind": "governs_policy", "right_edge_kind": "governs_service"}
      }|}
  in
  check (st = 200) "join with sink -> 200";
  check (jbool "fixpoint_reached" res && not (jbool "budget_exhausted" res)) "join reached fixpoint";
  let matches = jarr "matches" res in
  check (List.length matches = 2) "exactly 2 semantic policy->service pairs matched";
  check (jint "sink_committed" res = 2) "sink committed 2 bitemporal records";
  let sink_keys = jarr "sink_keys" res in
  let first_sink_key = match sink_keys with JString k :: _ -> k | _ -> failwith "no sink key" in
  (* Verify GET /v1/graph sees the materialized semantic sink edges *)
  let gst, graph =
    get_json store "/v1/graph" [ ("type", "policy_binding"); ("key", first_sink_key); ("direction", "out"); ("depth", "1") ]
  in
  check (gst = 200 && jbool "found" graph && jint "edge_count" graph = 2) "graph sees pinned sink refs"

let test_expand_deferral_policies_and_bitemporal store =
  ignore (append store ~id:"n0" ~ts:2000L ~entity_type:"node" ~key:"n0"
            ~refs:[ ref_to "calls" "node" "n1" ] {|{"summary":"checkout payments pii ingress"}|});
  ignore (append store ~id:"n1" ~ts:2000L ~entity_type:"node" ~key:"n1"
            ~refs:[ ref_to "calls" "node" "n2" ] {|{"summary":"payments billing ledger pii"}|});
  ignore (append store ~id:"n2" ~ts:2000L ~entity_type:"node" ~key:"n2"
            ~refs:[ ref_to "calls" "node" "n3" ] {|{"summary":"settlement billing pii archive"}|});
  ignore (append store ~id:"n3" ~ts:2000L ~entity_type:"node" ~key:"n3"
            {|{"summary":"audit billing cardholder pii vault"}|});
  let t1_lsn = (Disk_store.stats store).committed_lsn in
  ignore (append store ~id:"n4" ~ts:3000L ~entity_type:"node" ~key:"n4"
            ~refs:[ ref_to "calls" "node" "n3" ] {|{"summary":"future payments pii export"}|});

  (* Tight budget forces deferral (FIFO) rather than dropping work *)
  let st1, r1 =
    post_json store "/v1/semantic/expand"
      (Printf.sprintf
         {|{
           "seed": {"keys": [{"entity_type": "node", "key": "n0"}]},
           "policies": {"keys": [{"entity_type": "policy", "key": "pii-encryption"}]},
           "target_type": "node",
           "criterion": "payments billing pii data flow",
           "direction": "out",
           "known_at": %Ld,
           "min_probability": 0.1,
           "budget": {"max_judgements": 2, "max_frontier": 1, "max_rounds": 1}
         }|}
         t1_lsn)
  in
  check (st1 = 200) "expand round 1 -> 200";
  check (jbool "budget_exhausted" r1) "round 1 hit tight budget";
  let def1 = jarr "deferred" r1 and vis1 = jarr "visited" r1 in
  check (List.length def1 >= 1) "round 1 deferred overflow frontier FIFO";

  (* Resume from deferred + visited to finish toward fixpoint at same known_at *)
  let st2, r2 =
    post_json store "/v1/semantic/expand"
      (Printf.sprintf
         {|{
           "deferred": %s,
           "visited": %s,
           "policies": {"keys": [{"entity_type": "policy", "key": "pii-encryption"}]},
           "target_type": "node",
           "criterion": "payments billing pii data flow",
           "direction": "out",
           "known_at": %Ld,
           "min_probability": 0.1,
           "budget": {"max_judgements": 32, "max_frontier": 16, "max_rounds": 5}
         }|}
         (json_to_string (JArray def1)) (json_to_string (JArray vis1)) t1_lsn)
  in
  check (st2 = 200 && jbool "fixpoint_reached" r2) "resumed expand reached fixpoint";
  (* Bitemporal check: n4 (written after t1_lsn) must never appear in visited *)
  let vis2 = jarr "visited" r2 in
  check (not (List.exists (fun x -> jstr "key" x = "n4") vis2)) "future n4 isolated at known_at=T1";

  (* Whole-path confirmation unit check for >2 judged hops *)
  let widx = Snapshot_cache.get_walk (Snapshot_cache.create ()) store ~known_at:t1_lsn ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
  let whole_path_calls = ref 0 in
  let custom_judge ~criterion:_ ~rows =
    if List.length rows > 2 then (
      incr whole_path_calls;
      Ok { Semantic_judge.matched = true; label = "match"; probability = 0.92; model = "custom-path-verifier" })
    else Ok { Semantic_judge.matched = true; label = "match"; probability = 0.85; model = "custom-hop" }
  in
  let eres =
    ok
      (Semantic_expand.run_expand widx.walk
         {
           seed = { entity_type = None; field = None; value = None; query = None; keys = [ { entity_type = "node"; key = "n0" } ] };
           deferred_in = []; visited_in = []; policies = None; target_type = Some "node";
           criterion = "multi-hop propagation"; use_stored_edges = true; direction = Graph_walk.Out;
           edge_kinds = [ "calls" ]; candidate_threshold = None; confirm_long_paths = true;
           budget = { max_judgements = 32; max_frontier = 16; max_rounds = 4; max_candidates_per_row = 16 };
           judge = Semantic_judge.Custom custom_judge; known_at = t1_lsn; valid_at = Int64.max_int; include_payload = false;
         })
  in
  check (!whole_path_calls >= 1) "whole-path confirmation invoked for >2 judged hops";
  check (List.exists (fun (m : Semantic_join.matched_pair) -> m.hop = 3 && m.path_confirmed = Some true) eres.matches)
    "hop 3 match records path_confirmed=Some true"

let () =
  with_temp_store (fun store ->
      test_budget_and_join_sink store;
      test_expand_deferral_policies_and_bitemporal store);
  Printf.printf "PASS: test_semantic_join (budget, sink, deferral+resume, policies+whole-path+bitemporal)\n%!"
