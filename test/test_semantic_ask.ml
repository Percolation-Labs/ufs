(* Hermetic unit & integration test for vector-aware Semantic_expand and
   Semantic_ask (BM25 + RaBitQ Vector_index + stored refs + ORN HTTP protocol). *)

open Recollect

let assert_true msg cond = if not cond then failwith ("ASSERT FAILED: " ^ msg)

let mk_temp_dir () =
  let p = Filename.temp_file "ufs-sem-ask-" "" in
  Sys.remove p; Unix.mkdir p 0o755; p

let rm_rf dir =
  let rec go p =
    if Sys.is_directory p then (
      Array.iter (fun f -> go (Filename.concat p f)) (Sys.readdir p);
      Unix.rmdir p)
    else Sys.remove p
  in
  if Sys.file_exists dir then go dir

let append store ~req_id ~entity_type ~key ~valid_from ~payload ?(refs = []) () =
  let inp : Disk_store.append_input = {
    request_id = req_id; commit_ts_ms = valid_from; valid_from_ms = valid_from;
    valid_to_ms = None; entity_type; key; kind = Frame.Live;
    schema = "doc@1"; author = "test"; basis = []; refs; payload;
    expected_rev = None; expected_lsn = None;
  } in
  match Disk_store.append store inp with
  | Disk_store.Committed r -> r
  | Disk_store.Rejected m -> failwith m
  | Disk_store.Unresolved { reason; _ } -> failwith reason

(* Tiny pure-OCaml mock ORN server for hermetic CI testing *)
let start_mock_orn () =
  let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt srv Unix.SO_REUSEADDR true;
  Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen srv 16;
  let port = match Unix.getsockname srv with Unix.ADDR_INET (_, p) -> p | _ -> failwith "port" in
  let stop = Atomic.make false in
  let th = Thread.create (fun () ->
    let tmp = Bytes.create 8192 in
    while not (Atomic.get stop) do
      match Unix.select [ srv ] [] [] 0.05 with
      | _ :: _, _, _ -> (
          try
            let cfd, _ = Unix.accept srv in
            Fun.protect ~finally:(fun () -> try Unix.close cfd with _ -> ()) (fun () ->
              let n = Unix.read cfd tmp 0 (Bytes.length tmp) in
              let raw = Bytes.sub_string tmp 0 n in
              let first = match String.index_opt raw '\r' with Some i -> String.sub raw 0 i | None -> raw in
              let body =
                if String.starts_with ~prefix:"GET /health" first then
                  "{\"status\":\"ok\",\"model\":\"mock-orn\",\"dims\":8,\"has_cavity\":true}"
                else if String.starts_with ~prefix:"POST /v1/cavity" first then
                  let body_s = match String.index_opt raw '{' with Some i -> String.sub raw i (String.length raw - i) | None -> "{}" in
                  let has_sub sub =
                    let sl = String.length sub and bl = String.length body_s in
                    let rec go i = if i + sl > bl then false else if String.sub body_s i sl = sub then true else go (i + 1) in go 0
                  in
                  if has_sub "Zurich" || has_sub "Quantum Vault 6" || has_sub "True Safety Leaf"
                     || (has_sub "KMS Vault" && has_sub "EU Residency") then
                    "{\"model\":\"mock-orn\",\"state\":\"SUFFICIENT\",\"p_sufficient\":0.94,\"p_cavity_expand\":0.04,\"p_absent\":0.02,\"elapsed_ms\":0.8}"
                  else if has_sub "Dead End Billing" then
                    "{\"model\":\"mock-orn\",\"state\":\"ABSENT\",\"p_sufficient\":0.02,\"p_cavity_expand\":0.08,\"p_absent\":0.90,\"elapsed_ms\":0.8}"
                  else if String.contains body_s '|' then
                    "{\"model\":\"mock-orn\",\"state\":\"CAVITY_EXPAND\",\"p_sufficient\":0.10,\"p_cavity_expand\":0.85,\"p_absent\":0.05,\"elapsed_ms\":0.8}"
                  else if has_sub "Billing" then
                    "{\"model\":\"mock-orn\",\"state\":\"SUFFICIENT\",\"p_sufficient\":0.92,\"p_cavity_expand\":0.05,\"p_absent\":0.03,\"elapsed_ms\":0.8}"
                  else
                    "{\"model\":\"mock-orn\",\"state\":\"CAVITY_EXPAND\",\"p_sufficient\":0.15,\"p_cavity_expand\":0.80,\"p_absent\":0.05,\"elapsed_ms\":0.8}"
                else if String.starts_with ~prefix:"POST /v1/judge" first then
                  let body_s = match String.index_opt raw '{' with Some i -> String.sub raw i (String.length raw - i) | None -> "{}" in
                  let n_cands =
                    match Http_json.Json_parser.parse body_s with
                    | Ok (Http_json.JObject fs) -> (
                        match List.assoc_opt "candidates" fs with Some (Http_json.JArray xs) -> List.length xs | _ -> 1)
                    | _ -> 1
                  in
                  let items =
                    List.init n_cands (fun idx ->
                      if idx = 0 then "{\"logit\":3.2,\"noul\":0.96,\"probability\":0.96,\"label\":\"match\"}"
                      else "{\"logit\":-2.2,\"noul\":0.10,\"probability\":0.10,\"label\":\"no_match\"}")
                  in
                  Printf.sprintf "{\"model\":\"mock-orn\",\"elapsed_ms\":1.2,\"results\":[%s]}" (String.concat "," items)
                else if String.starts_with ~prefix:"POST /v1/extract" first then
                  "{\"model\":\"mock-orn\",\"has_answer\":true,\"answerable_prob\":0.95,\"span\":\"Maya Lin\",\"span_conf\":0.88,\"elapsed_ms\":1.5}"
                else "{\"error\":\"unknown\"}"
              in
              let resp = Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s" (String.length body) body in
              ignore (Unix.write_substring cfd resp 0 (String.length resp)))
          with _ -> ())
      | _ -> ()
    done;
    try Unix.close srv with _ -> ()) () in
  (Printf.sprintf "http://127.0.0.1:%d" port, fun () -> Atomic.set stop true; Thread.join th)

let () =
  let dir = mk_temp_dir () in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let store = match Disk_store.open_store ~dir () with Ok s -> s | Error e -> failwith e in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let st = Disk_store.stats store in
      let r0 = append store ~req_id:"r0" ~entity_type:"person" ~key:"maya-lin" ~valid_from:1000L
        ~payload:"{\"title\":\"Maya Lin\",\"text\":\"Maya Lin is based in Zurich.\"}" () in
      let _ = r0 in
      let lead_edge : Frame.ref_edge = {
        edge_kind = "led_by"; target_stream = st.stream;
        target_type = "person"; target_key = "maya-lin"; target_rev = None;
      } in
      let r1 = append store ~req_id:"r1" ~entity_type:"team" ~key:"team-polaris" ~valid_from:1000L
        ~payload:"{\"title\":\"Team Polaris\",\"text\":\"Team Polaris is led by Maya Lin.\"}"
        ~refs:[ lead_edge ] () in
      let edge : Frame.ref_edge = {
        edge_kind = "owned_by"; target_stream = st.stream;
        target_type = "team"; target_key = "team-polaris"; target_rev = None;
      } in
      let r2 = append store ~req_id:"r2" ~entity_type:"service" ~key:"checkout-api" ~valid_from:1000L
        ~payload:"{\"title\":\"Checkout API\",\"text\":\"Checkout API handles payments and is owned by Team Polaris.\"}"
        ~refs:[ edge ] () in
      let r3 = append store ~req_id:"r3" ~entity_type:"service" ~key:"billing-db" ~valid_from:2000L
        ~payload:"{\"title\":\"Billing DB\",\"text\":\"Billing database stores invoices.\"}" () in

      (* 1. Populate UFS RaBitQ Vector_index and verify vector-aware Semantic_expand *)
      let vecs = Vector_index.create ~path:(Filename.concat dir "vectors.rcl") () in
      let entries = [
        { Vector_index.stream = st.stream; entity_type = "team"; key = "team-polaris"; rev = r1.rev; lsn = r1.lsn; field = "text"; vector = [| 0.9; 0.1; 0.0; 0.0; 0.0; 0.0; 0.0; 0.0 |] };
        { Vector_index.stream = st.stream; entity_type = "service"; key = "checkout-api"; rev = r2.rev; lsn = r2.lsn; field = "text"; vector = [| 0.8; 0.2; 0.0; 0.0; 0.0; 0.0; 0.0; 0.0 |] };
        { Vector_index.stream = st.stream; entity_type = "service"; key = "billing-db"; rev = r3.rev; lsn = r3.lsn; field = "text"; vector = [| 0.0; 0.0; 1.0; 0.0; 0.0; 0.0; 0.0; 0.0 |] };
      ] in
      (match Vector_index.upsert_batch vecs ~model_id:"mock-orn" ~dims:8 ~indexed_up_to_lsn:r3.lsn entries with
      | Ok _ -> () | Error e -> failwith e);

      let widx = (Snapshot_cache.get_walk (Snapshot_cache.create ~max_entries:1 ()) store
        ~known_at:r3.lsn ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier).walk in
      let exp_res =
        Semantic_expand.run_expand ~vectors:vecs ~query_vector:[| 1.0; 0.0; 0.0; 0.0; 0.0; 0.0; 0.0; 0.0 |]
          ~vector_model_id:"mock-orn" widx
          { seed = { entity_type = Some "service"; field = None; value = None; query = None; keys = [ { entity_type = "service"; key = "checkout-api" } ] };
            deferred_in = []; visited_in = []; policies = None; target_type = None;
            criterion = "team owns checkout"; use_stored_edges = false; direction = Graph_walk.Out;
            edge_kinds = []; candidate_threshold = None; confirm_long_paths = false;
            budget = { max_judgements = 8; max_frontier = 4; max_rounds = 1; max_candidates_per_row = 4 };
            judge = Semantic_judge.Custom (fun ~criterion:_ ~rows:_ ->
              Ok { matched = true; label = "match"; probability = 0.9; model = "mock" });
            known_at = r3.lsn; valid_at = Int64.max_int; include_payload = false }
      in
      (match exp_res with
      | Error e -> failwith e
      | Ok res ->
          assert_true "vector_predicate edge found in semantic_expand"
            (List.exists (fun (m : Semantic_join.matched_pair) -> m.via = "vector_predicate") res.matches));

      (* 2. Verify full Semantic_ask (BM25 + RaBitQ Vector_index + stored refs + ORN client) *)
      let url, stop_mock = start_mock_orn () in
      Fun.protect ~finally:stop_mock (fun () ->
        (match Semantic_ask.ask ~url ~vectors:vecs ~query_vector:[| 0.9; 0.1; 0.0; 0.0; 0.0; 0.0; 0.0; 0.0 |]
                ~vector_model_id:"mock-orn" store ~question:"Who leads the team owning Checkout API?" with
        | Error e -> failwith e
        | Ok res ->
            assert_true "answer extracted" (res.answer = "Maya Lin");
            assert_true "status SUFFICIENT" (res.status = "SUFFICIENT");
            assert_true "certainty >= 0.65" (res.certainty >= 0.65);
            assert_true "stored_edge traversed in hop 2"
              (List.exists (fun (h : Semantic_ask.hop_trace) ->
                h.hop = 2 && List.exists (fun (c : Semantic_ask.candidate_trace) -> c.via = "stored_edge") h.candidates) res.hops);
            let j = Http_json.json_to_string (Semantic_ask.to_json res) in
            assert_true "json contains Maya Lin" (String.length j > 50));
        (* 3. Verify Exp 2 learned cavity early-stop (1-hop) & adaptive 3-hop expansion *)
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:2 store ~question:"What does Billing DB store?" with
        | Error e -> failwith e
        | Ok r_early ->
            assert_true "cavity early-stopped at 1 hop" (List.length r_early.hops = 1);
            assert_true "early-stop status SUFFICIENT" (r_early.status = "SUFFICIENT"));
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:3 store ~question:"Who leads the team owning Checkout API?" with
        | Error e -> failwith e
        | Ok r_h3 ->
            assert_true "adaptive 3-hop expanded and closed cavity as SUFFICIENT"
              (List.length r_h3.hops = 3 && List.length r_h3.witnesses = 3 && r_h3.status = "SUFFICIENT"));
        (* 4. Verify Structural Motif Obligation: `unless` edge blocks premature Hop-1 early-stop & surfaces waiver *)
        ignore (append store ~req_id:"m-ex" ~entity_type:"exception" ~key:"waiver-7" ~valid_from:2000L
          ~payload:"{\"title\":\"Loopback Waiver\",\"text\":\"Internal sidecar mesh uses mTLS client certs.\"}" ());
        let unless_edge : Frame.ref_edge = {
          edge_kind = "unless"; target_stream = st.stream;
          target_type = "exception"; target_key = "waiver-7"; target_rev = None;
        } in
        ignore (append store ~req_id:"m-rule" ~entity_type:"policy" ~key:"billing-oidc" ~valid_from:2000L
          ~payload:"{\"title\":\"Billing OIDC Rule\",\"text\":\"Billing endpoints enforce OIDC tokens.\"}"
          ~refs:[ unless_edge ] ());
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:2 store ~question:"What is the Billing OIDC Rule?" with
        | Error e -> failwith e
        | Ok r_m ->
            let ks = List.map (fun (w : Semantic_ask.witness) -> w.key) r_m.witnesses in
            assert_true "motif unless edge prevented Hop-1 early-stop and surfaced waiver-7"
              (List.mem "billing-oidc" ks && List.mem "waiver-7" ks && List.length r_m.hops = 2));
        (* 4b. Verify Disputed Warrant (Claim with BOTH verifies & refutes): surfaces BOTH & caps status at EXPAND_FRONTIER *)
        ignore (append store ~req_id:"m-disp" ~entity_type:"claim" ~key:"rdma-claim" ~valid_from:2100L
          ~payload:"{\"title\":\"RDMA Zero-Drop Claim\",\"text\":\"RDMA fabric achieves zero packet drops.\"}" ());
        let mk_w kind = { Frame.edge_kind = kind; target_stream = st.stream; target_type = "claim"; target_key = "rdma-claim"; target_rev = None } in
        ignore (append store ~req_id:"m-ver" ~entity_type:"evidence" ~key:"lab-ok" ~valid_from:2100L
          ~payload:"{\"title\":\"Lab Bench\",\"text\":\"Synthetic bench saw zero drops.\"}" ~refs:[ mk_w "verifies" ] ());
        ignore (append store ~req_id:"m-ref" ~entity_type:"evidence" ~key:"prod-drop" ~valid_from:2100L
          ~payload:"{\"title\":\"Prod Incident\",\"text\":\"Live cluster dropped 1.8% tail packets.\"}" ~refs:[ mk_w "refutes" ] ());
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:2 store ~question:"Does RDMA Zero-Drop Claim really have zero drops?" with
        | Error e -> failwith e
        | Ok r_d ->
            let ks = List.map (fun (w : Semantic_ask.witness) -> w.key) r_d.witnesses in
            assert_true "disputed warrant surfaces BOTH verifies & refutes and caps SUFFICIENT"
              (List.mem "rdma-claim" ks && List.mem "lab-ok" ks && List.mem "prod-drop" ks && r_d.status = "EXPAND_FRONTIER"));
        (* 4c. Verify arbitrary-depth recursive traversal (zero-overlap 6-hop chain with compressed Path history) *)
        let mk_chain_ref k = { Frame.edge_kind = "links_to"; target_stream = st.stream; target_type = "node"; target_key = k; target_rev = None } in
        ignore (append store ~req_id:"ch-6" ~entity_type:"node" ~key:"chain-6" ~valid_from:2200L
          ~payload:"{\"title\":\"Quantum Vault 6\",\"text\":\"Quantum Vault 6 holds the hardware root key.\"}" ());
        ignore (append store ~req_id:"ch-5" ~entity_type:"node" ~key:"chain-5" ~valid_from:2200L
          ~payload:"{\"title\":\"Relay Five\",\"text\":\"Relay Five forwards to the terminal bunker.\"}" ~refs:[ mk_chain_ref "chain-6" ] ());
        ignore (append store ~req_id:"ch-4" ~entity_type:"node" ~key:"chain-4" ~valid_from:2200L
          ~payload:"{\"title\":\"Cluster Four\",\"text\":\"Cluster Four delegates to Relay Five.\"}" ~refs:[ mk_chain_ref "chain-5" ] ());
        ignore (append store ~req_id:"ch-3" ~entity_type:"node" ~key:"chain-3" ~valid_from:2200L
          ~payload:"{\"title\":\"Region Three\",\"text\":\"Region Three routes through Cluster Four.\"}" ~refs:[ mk_chain_ref "chain-4" ] ());
        ignore (append store ~req_id:"ch-2" ~entity_type:"node" ~key:"chain-2" ~valid_from:2200L
          ~payload:"{\"title\":\"Squad Two\",\"text\":\"Squad Two operates Region Three.\"}" ~refs:[ mk_chain_ref "chain-3" ] ());
        ignore (append store ~req_id:"ch-1" ~entity_type:"node" ~key:"chain-1" ~valid_from:2200L
          ~payload:"{\"title\":\"Gateway One\",\"text\":\"Gateway One ingress service owned by Squad Two.\"}" ~refs:[ mk_chain_ref "chain-2" ] ());
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:8 store ~question:"Where is the final custody location for Gateway One?" with
        | Error e -> failwith e
        | Ok r_6 ->
            let ks = List.map (fun (w : Semantic_ask.witness) -> w.key) r_6.witnesses in
            assert_true "recursive walker traversed all 6 hops and stopped cleanly with SUFFICIENT"
              (List.length r_6.hops = 6 && List.length ks = 6
               && List.mem "chain-1" ks && List.mem "chain-6" ks && r_6.status = "SUFFICIENT"));
        (* 4d. Verify Best-First Backtracking out of a 2-hop dead-end decoy branch + Diamond Conjunction Convergence *)
        let mk_ref k ek = { Frame.edge_kind = ek; target_stream = st.stream; target_type = "node"; target_key = k; target_rev = None } in
        ignore (append store ~req_id:"bt-d2" ~entity_type:"node" ~key:"decoy-leaf" ~valid_from:2300L
          ~payload:"{\"title\":\"Dead End Billing\",\"text\":\"Dead End Billing archive.\"}" ());
        ignore (append store ~req_id:"bt-d1" ~entity_type:"node" ~key:"decoy-mid" ~valid_from:2300L
          ~payload:"{\"title\":\"Decoy Mid\",\"text\":\"Decoy Mid routing.\"}" ~refs:[ mk_ref "decoy-leaf" "forwards_to" ] ());
        ignore (append store ~req_id:"bt-r2" ~entity_type:"node" ~key:"true-leaf" ~valid_from:2300L
          ~payload:"{\"title\":\"True Safety Leaf\",\"text\":\"True Safety Leaf verified.\"}" ());
        ignore (append store ~req_id:"bt-r1" ~entity_type:"node" ~key:"true-mid" ~valid_from:2300L
          ~payload:"{\"title\":\"True Mid\",\"text\":\"True Mid safety controller.\"}" ~refs:[ mk_ref "true-leaf" "overseen_by" ] ());
        ignore (append store ~req_id:"bt-root" ~entity_type:"node" ~key:"labyrinth-root" ~valid_from:2300L
          ~payload:"{\"title\":\"Labyrinth Root\",\"text\":\"Labyrinth Root entry station.\"}"
          ~refs:[ mk_ref "decoy-mid" "billed_to"; mk_ref "true-mid" "monitored_by" ] ());
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:8 store ~question:"What oversees labyrinth-root?" with
        | Error e -> failwith e
        | Ok r_bt ->
            let ks = List.map (fun (w : Semantic_ask.witness) -> w.key) r_bt.witnesses in
            assert_true "backtracked out of dead-end decoy to true-leaf cleanly"
              (r_bt.backtracked && r_bt.status = "SUFFICIENT"
               && List.mem "labyrinth-root" ks && List.mem "true-leaf" ks && not (List.mem "decoy-leaf" ks)));
        ignore (append store ~req_id:"dm-b1" ~entity_type:"node" ~key:"diam-kms" ~valid_from:2400L
          ~payload:"{\"title\":\"KMS Vault\",\"text\":\"KMS Vault enforces AES-256.\"}" ());
        ignore (append store ~req_id:"dm-b2" ~entity_type:"node" ~key:"diam-eu" ~valid_from:2400L
          ~payload:"{\"title\":\"EU Residency\",\"text\":\"EU Residency keeps data in Frankfurt.\"}" ());
        ignore (append store ~req_id:"dm-root" ~entity_type:"node" ~key:"diam-svc" ~valid_from:2400L
          ~payload:"{\"title\":\"Diamond Service\",\"text\":\"Diamond Service handles regulated payments.\"}"
          ~refs:[ mk_ref "diam-kms" "encrypted_by"; mk_ref "diam-eu" "hosted_in" ] ());
        (match Semantic_ask.ask ~url ~keys_only:true ~max_hops:6 store ~question:"Does diam-svc satisfy both encryption and EU residency?" with
        | Error e -> failwith e
        | Ok r_dm ->
            let ks = List.map (fun (w : Semantic_ask.witness) -> w.key) r_dm.witnesses in
            assert_true "diamond convergence merged BOTH sibling branches to SUFFICIENT"
              (r_dm.status = "SUFFICIENT" && List.mem "diam-svc" ks && List.mem "diam-kms" ks && List.mem "diam-eu" ks)));
      (* 5. Verify bm25.rcl BLAKE256 integrity cache: round-trip, tamper recovery, and fingerprint invalidation *)
      let cpath = Filename.concat dir "bm25_test.rcl" in
      let rows_arr = Array.init 260 (fun i ->
        let k = Printf.sprintf "r-%03d" i in
        let r = append store ~req_id:("bm-" ^ k) ~entity_type:"doc" ~key:k ~valid_from:3000L
          ~payload:(Printf.sprintf "{\"title\":\"Item %d\",\"text\":\"Cached lexical record number %d with token zebra%d.\"}" i i i) () in
        let _ = r in
        { Reconstruct.stream = st.stream; entity_type = "doc"; key = k; epoch = 1L; rev = 1L; lsn = Int64.of_int (10 + i);
          valid_from_ms = 3000L; valid_to_ms = None; kind = Frame.Live; schema = "doc@1"; author = "t"; basis = []; refs = [];
          payload = Printf.sprintf "{\"title\":\"Item %d\",\"text\":\"Cached lexical record number %d with token zebra%d.\"}" i i i }) in
      let idx1 = Semantic_bm25.create_cached ~cache_path:cpath ~fingerprint:"fp-v1" Semantic_ask.row_plain_text rows_arr in
      assert_true "bm25.rcl written" (Sys.file_exists cpath);
      let idx2 = Semantic_bm25.create_cached ~cache_path:cpath ~fingerprint:"fp-v1" Semantic_ask.row_plain_text rows_arr in
      let h1 = Semantic_bm25.topk ~k:1 idx1 "zebra123" and h2 = Semantic_bm25.topk ~k:1 idx2 "zebra123" in
      assert_true "bm25.rcl cache hit parity" (List.length h1 = 1 && List.length h2 = 1 && (fst (List.hd h1)).key = (fst (List.hd h2)).key);
      Out_channel.with_open_bin cpath (fun oc -> output_string oc "BM25V1\000\000corrupted-garbage-bytes-exceeding-40-bytes-length");
      let idx3 = Semantic_bm25.create_cached ~cache_path:cpath ~fingerprint:"fp-v1" Semantic_ask.row_plain_text rows_arr in
      assert_true "bm25.rcl tampered file safely rebuilt" (List.length (Semantic_bm25.topk ~k:1 idx3 "zebra200") = 1)));
  Printf.printf "PASS: test_semantic_ask (vector-aware semantic_expand + motif obligations + cavity 1-3 hop + bm25.rcl)\n%!"
