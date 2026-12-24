open Recollect
open Http_json

let ok = function Ok x -> x | Error e -> failwith e
let check cond msg = if not cond then failwith ("FAIL: " ^ msg)

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jint k j = match jfield k j with Some (JInt n) -> Int64.to_int n | _ -> failwith ("missing int " ^ k)
let jarr k j = match jfield k j with Some (JArray xs) -> xs | _ -> failwith ("missing array " ^ k)
let jobj k j = match jfield k j with Some (JObject fs) -> fs | _ -> failwith ("missing object " ^ k)
let jfloat k j = match jfield k j with Some (JFloat f) -> f | Some (JInt n) -> Int64.to_float n | _ -> failwith ("missing float " ^ k)

let post_json ?auth ?(headers = []) store path body =
  let resp = Http_server.handle_request ?auth store { Http_server.meth = "POST"; path; query = []; headers; body } in
  (resp.status, ok (Json_parser.parse resp.body))

let append store ~id ~ts ~entity_type ~key ?(refs = []) payload =
  match
    Disk_store.append store
      { request_id = id; commit_ts_ms = ts; valid_from_ms = ts; valid_to_ms = None;
        entity_type; key; kind = Frame.Live; schema = "sem.jev@1"; author = "tester";
        basis = []; refs; payload; expected_rev = None; expected_lsn = None }
  with
  | Disk_store.Committed r -> r.lsn
  | _ -> failwith ("append failed: " ^ id)

let ref_to kind target_type target_key : Frame.ref_edge =
  { edge_kind = kind; target_stream = "main"; target_type; target_key; target_rev = None }

let with_temp_store f =
  let dir = Filename.temp_file "ufs-sem-jev-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o700;
  let store = ok (Disk_store.open_store ~dir ~stream:"main" ()) in
  Fun.protect
    ~finally:(fun () ->
      Disk_store.close store;
      Array.iter (fun n -> Unix.unlink (Filename.concat dir n)) (Sys.readdir dir);
      Unix.rmdir dir)
    (fun () -> f store)

let with_mock_jev_server ~handler f =
  let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt srv Unix.SO_REUSEADDR true;
  Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen srv 8;
  let port = match Unix.getsockname srv with Unix.ADDR_INET (_, p) -> p | _ -> failwith "no port" in
  let stop = ref false in
  let th =
    Thread.create
      (fun () ->
        while not !stop do
          let rd, _, _ = Unix.select [ srv ] [] [] 0.05 in
          if rd <> [] then
            let c, _ = Unix.accept srv in
            Fun.protect
              ~finally:(fun () -> try Unix.close c with Unix.Unix_error _ -> ())
              (fun () ->
                Unix.setsockopt_float c Unix.SO_RCVTIMEO 2.0;
                let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
                let rec read_head () =
                  let s = Buffer.contents buf in
                  let rec find i =
                    if i + 3 >= String.length s then None
                    else if String.sub s i 4 = "\r\n\r\n" then Some i
                    else find (i + 1)
                  in
                  match find 0 with
                  | Some sep -> sep
                  | None ->
                      let n = Unix.read c tmp 0 4096 in
                      if n = 0 then String.length s else (Buffer.add_subbytes buf tmp 0 n; read_head ())
                in
                let sep = read_head () in
                let raw = Buffer.contents buf in
                let head = String.sub raw 0 sep in
                let cl =
                  List.fold_left
                    (fun acc line ->
                      let l = String.lowercase_ascii (String.trim line) in
                      if String.starts_with ~prefix:"content-length:" l then
                        Option.value (int_of_string_opt (String.trim (String.sub l 15 (String.length l - 15)))) ~default:acc
                      else acc)
                    0 (String.split_on_char '\n' head)
                in
                let body_start = sep + 4 in
                while Buffer.length buf - body_start < cl do
                  let n = Unix.read c tmp 0 (min 4096 (cl - (Buffer.length buf - body_start))) in
                  if n > 0 then Buffer.add_subbytes buf tmp 0 n
                done;
                let resp_body = handler (String.sub (Buffer.contents buf) body_start cl) in
                let resp =
                  Printf.sprintf
                    "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                    (String.length resp_body) resp_body
                in
                ignore (Unix.write_substring c resp 0 (String.length resp)))
        done)
      ()
  in
  Fun.protect ~finally:(fun () -> stop := true; Thread.join th; Unix.close srv) (fun () -> f port)

let seed_fixture store =
  ignore (append store ~id:"p1" ~ts:1000L ~entity_type:"policy" ~key:"pii-encryption"
            {|{"domain":"payments","rule":"encrypt customer pii billing cardholder data at rest"}|});
  ignore (append store ~id:"p2" ~ts:1000L ~entity_type:"policy" ~key:"static-cache"
            {|{"domain":"cdn","rule":"cache public marketing documentation assets at edge"}|});
  ignore (append store ~id:"p3" ~ts:1000L ~entity_type:"policy" ~key:"uptime-sla"
            {|{"domain":"ops","rule":"publish public uptime and incident status dashboards"}|});
  ignore (append store ~id:"s1" ~ts:1000L ~entity_type:"service" ~key:"payments-api"
            ~refs:[ ref_to "calls" "service" "billing-ledger"; ref_to "calls" "service" "status-page" ]
            {|{"domain":"payments","summary":"processes customer pii billing cardholder data"}|});
  ignore (append store ~id:"s2" ~ts:1000L ~entity_type:"service" ~key:"docs-site"
            {|{"domain":"cdn","summary":"serves public marketing documentation assets"}|});
  ignore (append store ~id:"s3" ~ts:1000L ~entity_type:"service" ~key:"billing-ledger"
            {|{"domain":"payments","summary":"stores invoices and customer cardholder billing records"}|});
  ignore (append store ~id:"s4" ~ts:1000L ~entity_type:"service" ~key:"status-page"
            {|{"domain":"ops","summary":"public uptime dashboard with no customer data"}|})

let test_mock_jev_batching store =
  let http_calls = ref 0 and last_ents = ref 0 and last_qs = ref 0 in
  let handler body =
    incr http_calls;
    let j = ok (Json_parser.parse body) in
    let ents = jobj "entities" (JObject (jobj "state" j)) and qs = jobj "questions" j in
    last_ents := List.length ents;
    last_qs := List.length qs;
    let ans = List.map (fun (qid, _) -> (qid, JObject [ ("type", JString "noul"); ("noul", JFloat 0.91) ])) qs in
    json_to_string (JObject [ ("model", JString "jev-1.14.0"); ("answers", JObject ans) ])
  in
  with_mock_jev_server ~handler (fun port ->
      (* 1. Join 3 policies x 4 services = 12 pairs -> 1 single Jev HTTP call *)
      let st, res =
        post_json store "/v1/semantic/join"
          (Printf.sprintf
             {|{"left":{"entity_type":"policy"},"right":{"entity_type":"service"},"criterion":"policy governs service",
                "evaluator":{"type":"jev","url":"http://127.0.0.1:%d/v1/systemone","model":"jev-1.14.0","batch_size":16},
                "min_probability":0.7,"budget":{"max_judgements":20,"max_frontier":16}}|}
             port)
      in
      check (st = 200 && jint "judgements_used" res = 12) "join judged 12 pairs";
      check (jint "evaluator_calls" res = 1 && !http_calls = 1) "12 pairs sent in 1 batched Jev call";
      check (!last_ents = 7 && !last_qs = 12) "state.entities deduplicated (7 unique) with 12 noul questions";
      check (jfloat "probability" (List.hd (jarr "matches" res)) > 0.9) "calibrated noul probability preserved";

      (* 2. Chunking: batch_size=5 on 12 pairs -> exactly 3 HTTP calls *)
      http_calls := 0;
      let st_c, res_c =
        post_json store "/v1/semantic/join"
          (Printf.sprintf
             {|{"left":{"entity_type":"policy"},"right":{"entity_type":"service"},"criterion":"policy governs service",
                "evaluator":{"type":"jev","url":"http://127.0.0.1:%d/v1/systemone","model":"jev-1.14.0","batch_size":5},
                "min_probability":0.7,"budget":{"max_judgements":20,"max_frontier":16}}|}
             port)
      in
      check (st_c = 200 && jint "evaluator_calls" res_c = 3 && !http_calls = 3) "batch_size=5 chunks 12 pairs into 3 calls";

      (* 3. Wave batching on /v1/semantic/expand: 3 policies x 3 wave nodes + 2 edges = 11 judgements in <= 3 calls *)
      http_calls := 0;
      let st_e, res_e =
        post_json store "/v1/semantic/expand"
          (Printf.sprintf
             {|{"seed":{"keys":[{"entity_type":"service","key":"payments-api"}]},"policies":{"entity_type":"policy"},
                "target_type":"service","criterion":"propagates payments or ops policy","direction":"out",
                "evaluator":{"type":"jev","url":"http://127.0.0.1:%d/v1/systemone","model":"jev-1.14.0","batch_size":16},
                "min_probability":0.7,"budget":{"max_judgements":32,"max_frontier":8,"max_rounds":3}}|}
             port)
      in
      let ju = jint "judgements_used" res_e and ec = jint "evaluator_calls" res_e in
      check (st_e = 200 && ju = 11 && ec = 3 && !http_calls = 3)
        (Printf.sprintf "expand batched 11 judgements across waves into 3 calls (got ju=%d ec=%d)" ju ec))

let test_live_jev_if_enabled store =
  match (Sys.getenv_opt "UFS_LIVE_JEV_TEST", Sys.getenv_opt "JEV_API_KEY") with
  | Some "1", Some k when String.trim k <> "" ->
      let t0 = Unix.gettimeofday () in
      let st_j, res_j =
        post_json store "/v1/semantic/join"
          {|{"left":{"entity_type":"policy"},"right":{"entity_type":"service"},
             "criterion":"Does the policy govern the service based on its domain and data?",
             "evaluator":{"type":"jev","model":"jev-1.14.0","batch_size":16},
             "min_probability":0.5,"budget":{"max_judgements":20,"max_frontier":16},
             "sink":{"entity_type":"jev_policy_binding"}}|}
      in
      let dt_j = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0) in
      check (st_j = 200 && jint "judgements_used" res_j = 12 && jint "evaluator_calls" res_j = 1)
        "live Jev join batched 12 pairs into 1 HTTPS call";
      check (List.length (jarr "matches" res_j) = 4 && jint "sink_committed" res_j = 4)
        "live Jev join found exact 4/4 policy->service bindings";

      let t1 = Unix.gettimeofday () in
      let st_e, res_e =
        post_json store "/v1/semantic/expand"
          {|{"seed":{"keys":[{"entity_type":"service","key":"payments-api"}]},"policies":{"entity_type":"policy"},
             "target_type":"service","criterion":"Does the edge or policy relate to regulated customer payment/billing data?",
             "direction":"out","edge_kinds":["calls"],
             "evaluator":{"type":"jev","model":"jev-1.14.0","batch_size":16},
             "min_probability":0.5,"budget":{"max_judgements":24,"max_frontier":8,"max_rounds":3}}|}
      in
      let dt_e = int_of_float ((Unix.gettimeofday () -. t1) *. 1000.0) in
      let ju = jint "judgements_used" res_e and ec = jint "evaluator_calls" res_e in
      check (st_e = 200 && ju >= 5 && ec < ju) "live Jev expand batched judgements per wave";
      Printf.printf "  [LIVE JEV] join: 12 pairs in 1 HTTPS call (%d ms, 4/4 matches); expand: %d judgements in %d batched calls (%d ms)\n%!"
        dt_j ju ec dt_e
  | _ -> ()

let test_grant_auth store =
  let secret = "0123456789abcdef0123456789abcdef-sem-test-secret" in
  let auth = ok (Grant_auth.hs256_config ~secret ()) in
  let mk_hdr scopes =
    let tok = ok (Grant_jwt.sign_hs256 ~secret ~issuer:"uf-local" ~audience:"recollect" ~subject:"agent" ~scopes ~ttl_s:300 ()) in
    [ ("authorization", "Bearer " ^ tok) ]
  in
  let no_sink = {|{"left":{"keys":[{"entity_type":"policy","key":"pii-encryption"}]},"right":{"keys":[{"entity_type":"service","key":"payments-api"}]},"criterion":"pii","budget":{"max_judgements":4}}|} in
  let with_sink = {|{"left":{"keys":[{"entity_type":"policy","key":"pii-encryption"}]},"right":{"keys":[{"entity_type":"service","key":"payments-api"}]},"criterion":"pii","budget":{"max_judgements":4},"sink":{"entity_type":"auth_binding"}}|} in
  check (fst (post_json ~auth ~headers:(mk_hdr [ "recollect:read" ]) store "/v1/semantic/join" no_sink) = 200) "read grant allows read-only join";
  check (fst (post_json ~auth ~headers:(mk_hdr [ "recollect:read" ]) store "/v1/semantic/join" with_sink) = 403) "read-only grant rejected (403) with sink";
  check (fst (post_json ~auth ~headers:(mk_hdr [ "recollect:read"; "recollect:write" ]) store "/v1/semantic/join" with_sink) = 200) "read+write grant allows join with sink"

let () =
  with_temp_store (fun store ->
      seed_fixture store;
      test_mock_jev_batching store;
      test_live_jev_if_enabled store;
      test_grant_auth store);
  Printf.printf "PASS: test_semantic_jev (batched Jev join & wave expand, entity dedup, chunking, grant auth)\n%!"
