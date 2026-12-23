open Recollect

let ok = function Ok x -> x | Error e -> failwith e
let check cond msg = if not cond then failwith ("FAIL: " ^ msg)

let jfield k = function
  | Http_json.JObject pairs -> List.assoc_opt k pairs
  | _ -> None

let jstr k j = match jfield k j with Some (Http_json.JString s) -> s | _ -> failwith ("missing string " ^ k)
let jint k j = match jfield k j with Some (Http_json.JInt n) -> Int64.to_int n | _ -> failwith ("missing int " ^ k)
let jbool k j = match jfield k j with Some (Http_json.JBool b) -> b | _ -> failwith ("missing bool " ^ k)
let jarr k j = match jfield k j with Some (Http_json.JArray xs) -> xs | _ -> failwith ("missing array " ^ k)

let req ?(headers = []) ?(query = []) path =
  ({ Http_server.meth = "GET"; path; query; headers; body = "" } : Http_server.request)

let get_json ?auth store path query =
  let resp = Http_server.handle_request ?auth store (req ~query path) in
  (resp.status, ok (Http_json.Json_parser.parse resp.body))

let append store ~id ~valid_from ?valid_to ~entity_type ~key ?(kind = Frame.Live) ?(refs = []) payload =
  let input : Disk_store.append_input =
    {
      request_id = id; commit_ts_ms = valid_from; valid_from_ms = valid_from;
      valid_to_ms = valid_to; entity_type; key; kind; schema = "walk.test@1";
      author = "tester"; basis = []; refs; payload; expected_rev = None; expected_lsn = None;
    }
  in
  match Disk_store.append store input with
  | Disk_store.Committed r -> r.lsn
  | _ -> failwith ("append failed: " ^ id)

let ref_to ?rev kind target_type target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = "main"; target_type; target_key; target_rev = rev }

let with_temp_store f =
  let dir = Filename.temp_file "ufs-graph-walk-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let store = ok (Disk_store.open_store ~dir ~stream:"main" ()) in
  Fun.protect
    ~finally:(fun () ->
      Disk_store.close store;
      Array.iter (fun n -> Unix.unlink (Filename.concat dir n)) (Sys.readdir dir);
      Unix.rmdir dir)
    (fun () -> f store)

let run_suite store =
  (* T1: initial topology *)
  ignore (append store ~id:"p1" ~valid_from:1000L ~entity_type:"package" ~key:"tls-core"
            "{\"version\":\"1.0\",\"tier\":\"crypto\"}");
  ignore (append store ~id:"s1" ~valid_from:1000L ~entity_type:"service" ~key:"checkout-api"
            ~refs:[ ref_to "depends_on" "package" "tls-core" ]
            "{\"env\":\"prod\",\"status\":\"open\",\"summary\":\"Checkout latency critical path\"}");
  ignore (append store ~id:"d1" ~valid_from:1000L ~entity_type:"decision" ~key:"adr-001"
            "{\"status\":\"approved\",\"summary\":\"Initial TLS policy\"}");
  ignore (append store ~id:"iso" ~valid_from:1000L ~entity_type:"note" ~key:"island-note"
            "{\"topic\":\"isolated\"}");
  let t1_lsn = (Disk_store.stats store).committed_lsn in

  (* T2: late-arriving backdated advisory, superseding decision, and false-positive claim *)
  ignore (append store ~id:"adv1" ~valid_from:1000L ~entity_type:"advisory" ~key:"cve-99"
            ~refs:[ ref_to "affects" "package" "tls-core" ]
            "{\"severity\":\"critical\",\"cvss\":98,\"summary\":\"Zero-day in tls-core\"}");
  ignore (append store ~id:"d2" ~valid_from:2000L ~entity_type:"decision" ~key:"adr-001"
            "{\"status\":\"superseded\",\"summary\":\"Superseded TLS policy\"}");
  let fp_lsn =
    append store ~id:"fp1" ~valid_from:1000L ~entity_type:"claim" ~key:"false-lead"
      "{\"status\":\"open\",\"summary\":\"Blame checkout cache\"}"
  in
  ignore (append store ~id:"inc1" ~valid_from:1000L ~entity_type:"incident" ~key:"inc-404"
            ~refs:[ ref_to "impacts" "service" "checkout-api"; ref_to "cites" "claim" "false-lead" ]
            "{\"status\":\"open\",\"severity\":\"sev1\",\"summary\":\"Checkout latency spike\"}");
  let t2_lsn = (Disk_store.stats store).committed_lsn in

  (* T3: retract false-lead *)
  ignore (append store ~id:"ret1" ~valid_from:1000L ~entity_type:"claim" ~key:"false-lead"
            ~kind:(Frame.Retract fp_lsn) "");
  let t3_lsn = (Disk_store.stats store).committed_lsn in

  (* 1. /v1/catalog at T1 vs T2 *)
  let st1, cat1 = get_json store "/v1/catalog" [ ("known_at", Int64.to_string t1_lsn); ("valid_at", "1500") ] in
  check (st1 = 200) "catalog T1 200";
  check (jint "node_count" cat1 = 4) "catalog T1 node_count=4";
  check (jint "edge_count" cat1 = 1) "catalog T1 edge_count=1";
  let st2, cat2 = get_json store "/v1/catalog" [ ("known_at", Int64.to_string t2_lsn); ("valid_at", "1500") ] in
  check (st2 = 200 && jint "node_count" cat2 = 7 && jint "edge_count" cat2 = 4) "catalog T2 counts";
  check (List.length (jarr "entity_types" cat2) = 7) "catalog T2 has 7 entity types";
  check (List.length (jarr "edge_kinds" cat2) = 4) "catalog T2 has 4 edge triples";

  (* 2. /v1/index: arbitrary JSON field + keyword q= + bitemporal cutoff + live backward compat *)
  let _, idx_sev = get_json store "/v1/index" [ ("field", "severity"); ("value", "critical") ] in
  check (jstr "mode" idx_sev = "bitemporal" && jint "count" idx_sev = 1) "unindexed JSON field severity=critical";
  let _, idx_q =
    get_json store "/v1/index"
      [ ("q", "checkout latency"); ("known_at", Int64.to_string t2_lsn); ("valid_at", "1500") ]
  in
  check (jint "total_matches" idx_q = 2 && not (jbool "truncated" idx_q)) "keyword q=checkout latency hits 2";
  let _, idx_q_t1 =
    get_json store "/v1/index"
      [ ("q", "checkout latency"); ("known_at", Int64.to_string t1_lsn); ("valid_at", "1500") ]
  in
  check (jint "total_matches" idx_q_t1 = 1) "bitemporal cutoff hides T2 incident at T1";
  let _, idx_cap = get_json store "/v1/index" [ ("q", "checkout"); ("limit", "1") ] in
  check (jint "count" idx_cap = 1 && jint "total_matches" idx_cap >= 2 && jbool "truncated" idx_cap)
    "search limit sets truncated=true";
  let _, idx_live = get_json store "/v1/index" [ ("field", "status"); ("value", "open") ] in
  check (Option.is_some (jfield "frames" idx_live)) "live default_fields query keeps legacy frames shape";

  (* 3. /v1/graph: bidirectional, filtered, found vs unresolved, retracted incoming, limit, payload lazy *)
  let _, g_in =
    get_json store "/v1/graph"
      [
        ("type", "package"); ("key", "tls-core"); ("direction", "in");
        ("depth", "1"); ("known_at", Int64.to_string t2_lsn); ("valid_at", "1500");
      ]
  in
  check (jbool "found" g_in && jstr "direction" g_in = "in" && jint "edge_count" g_in = 2)
    "incoming 1-hop on tls-core finds checkout-api and cve-99";
  let seed = Option.get (jfield "seed" g_in) in
  check (jint "in_degree" seed = 2 && jint "out_degree" seed = 0) "seed carries routing degrees";
  check (Option.is_none (jfield "payload" seed)) "lazy mode omits full payload by default";

  let _, g_filt =
    get_json store "/v1/graph"
      [
        ("type", "package"); ("key", "tls-core"); ("direction", "in");
        ("edge_kind", "affects"); ("depth", "1"); ("include_payload", "true");
        ("known_at", Int64.to_string t2_lsn); ("valid_at", "1500");
      ]
  in
  check (jint "edge_count" g_filt = 1) "edge_kind=affects filters to 1 edge";
  let seed_full = Option.get (jfield "seed" g_filt) in
  check (Option.is_some (jfield "payload" seed_full)) "include_payload=true hydrates payload";

  let _, g_both =
    get_json store "/v1/graph"
      [
        ("type", "service"); ("key", "checkout-api"); ("direction", "both");
        ("depth", "1"); ("known_at", Int64.to_string t2_lsn); ("valid_at", "1500");
      ]
  in
  check (jint "edge_count" g_both = 2 && jint "node_count" g_both = 3)
    "direction=both on checkout-api yields inc-404 (in) and tls-core (out)";

  let _, g_iso = get_json store "/v1/graph" [ ("type", "note"); ("key", "island-note"); ("direction", "both") ] in
  check (jbool "found" g_iso && jint "edge_count" g_iso = 0) "isolated node: found=true, edge_count=0";

  let _, g_miss = get_json store "/v1/graph" [ ("type", "service"); ("key", "ghost"); ("direction", "both") ] in
  check (not (jbool "found" g_miss) && jfield "seed" g_miss = Some Http_json.JNull && jint "edge_count" g_miss = 0)
    "missing node: found=false, seed=null";

  let _, g_ret_in =
    get_json store "/v1/graph"
      [
        ("type", "claim"); ("key", "false-lead"); ("direction", "in"); ("depth", "1");
        ("known_at", Int64.to_string t3_lsn); ("valid_at", "1500");
      ]
  in
  check (not (jbool "found" g_ret_in) && jint "edge_count" g_ret_in = 1 && List.length (jarr "ref_observations" g_ret_in) = 1)
    "retracted target with direction=in reports found=false plus incoming edge and Retracted observation";

  let _, g_lim =
    get_json store "/v1/graph"
      [ ("type", "package"); ("key", "tls-core"); ("direction", "in"); ("depth", "2"); ("limit", "1") ]
  in
  check (jint "edge_count" g_lim = 1 && jbool "truncated" g_lim) "graph limit caps edges and sets truncated=true";

  let st_bad, _ = get_json store "/v1/graph" [ ("type", "package"); ("key", "tls-core"); ("direction", "sideways") ] in
  check (st_bad = 400) "invalid direction returns 400";

  (* 4. /v1/history with known_at cutoff *)
  let _, hist_all = get_json store "/v1/history" [ ("type", "decision"); ("key", "adr-001") ] in
  check (List.length (jarr "revisions" hist_all) = 2) "history without known_at sees 2 revisions";
  let _, hist_t1 =
    get_json store "/v1/history"
      [ ("type", "decision"); ("key", "adr-001"); ("known_at", Int64.to_string t1_lsn) ]
  in
  check (List.length (jarr "revisions" hist_t1) = 1) "history with known_at=T1 hides T2 revision";

  (* 5. Grants auth on /v1/catalog *)
  let secret = "0123456789abcdef0123456789abcdef" in
  let auth = ok (Grant_auth.hs256_config ~secret ()) in
  let st_unauth, _ = get_json ~auth store "/v1/catalog" [] in
  check (st_unauth = 401) "/v1/catalog requires bearer token when auth enabled";
  let tok_write =
    ok (Grant_jwt.sign_hs256 ~secret ~issuer:"uf-local" ~audience:"recollect" ~subject:"bot" ~scopes:[ "recollect:write" ] ~ttl_s:300 ())
  in
  let resp_forb = Http_server.handle_request ~auth store (req ~headers:[ ("Authorization", "Bearer " ^ tok_write) ] "/v1/catalog") in
  check (resp_forb.status = 403) "/v1/catalog rejects token without recollect:read";
  let tok_read =
    ok (Grant_jwt.sign_hs256 ~secret ~issuer:"uf-local" ~audience:"recollect" ~subject:"bot" ~scopes:[ "recollect:read" ] ~ttl_s:300 ())
  in
  let resp_ok = Http_server.handle_request ~auth store (req ~headers:[ ("Authorization", "Bearer " ^ tok_read) ] "/v1/catalog") in
  check (resp_ok.status = 200) "/v1/catalog accepts token with recollect:read"

let () =
  with_temp_store run_suite;
  print_endline "PASS: iterated graph-walk HTTP API (/v1/catalog, bitemporal /v1/index, bidirectional /v1/graph, /v1/history known_at, grants)"
