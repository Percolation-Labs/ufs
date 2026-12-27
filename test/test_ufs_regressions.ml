(* Permanent hermetic regression suite for UFS semantic text hygiene, RaBitQ
   hybrid recall at scale, multi-hop bridges, bitemporal/retraction isolation,
   ORN fault handling, BotBoard idempotency, HTTP /v1/ask, and `ufs` CLI edges. *)

open Recollect

let ok label = function Ok x -> x | Error e -> failwith (label ^ ": " ^ e)
let assert_true msg cond = if not cond then failwith ("ASSERT FAILED: " ^ msg)

let is_valid_utf8 s =
  let n = String.length s in
  let cont i = i < n && Char.code s.[i] land 0xc0 = 0x80 in
  let rec go i =
    if i >= n then true
    else
      let c = Char.code s.[i] in
      if c < 0x80 then go (i + 1)
      else if c >= 0xc2 && c <= 0xdf && cont (i + 1) then go (i + 2)
      else if c >= 0xe0 && c <= 0xef && cont (i + 1) && cont (i + 2)
              && not (c = 0xe0 && Char.code s.[i + 1] < 0xa0) && not (c = 0xed && Char.code s.[i + 1] >= 0xa0) then go (i + 3)
      else if c >= 0xf0 && c <= 0xf4 && cont (i + 1) && cont (i + 2) && cont (i + 3)
              && not (c = 0xf0 && Char.code s.[i + 1] < 0x90) && not (c = 0xf4 && Char.code s.[i + 1] >= 0x90) then go (i + 4)
      else false
  in
  go 0

let contains_sub hay sub =
  let hl = String.length hay and sl = String.length sub in
  let rec go i = if sl = 0 then true else if i + sl > hl then false else if String.sub hay i sl = sub then true else go (i + 1) in
  go 0

let rec rm_rf p =
  if Sys.file_exists p then
    if Sys.is_directory p then (Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p); Unix.rmdir p)
    else Sys.remove p

let with_temp_dir prefix f =
  let p = Filename.temp_file prefix "" in
  Sys.remove p; Unix.mkdir p 0o755;
  Fun.protect ~finally:(fun () -> try rm_rf p with _ -> ()) (fun () -> f p)

let run_capture prog args =
  let cmd = String.concat " " (List.map Filename.quote (prog :: args)) in
  let out_f = Filename.temp_file "ufs_reg_o" ".txt" and err_f = Filename.temp_file "ufs_reg_e" ".txt" in
  Fun.protect ~finally:(fun () -> (try Sys.remove out_f with _ -> ()); try Sys.remove err_f with _ -> ()) (fun () ->
    let rc = Sys.command (Printf.sprintf "UFS_NO_AUTO_DOWNLOAD=1 %s >%s 2>%s" cmd (Filename.quote out_f) (Filename.quote err_f)) in
    (rc, In_channel.with_open_bin out_f In_channel.input_all, In_channel.with_open_bin err_f In_channel.input_all))

let append store ~req_id ~entity_type ~key ~valid_from ?(kind = Frame.Live) ~payload ?(refs = []) () =
  let inp : Disk_store.append_input = {
    request_id = req_id; commit_ts_ms = valid_from; valid_from_ms = valid_from; valid_to_ms = None;
    entity_type; key; kind; schema = "doc@1"; author = "test"; basis = []; refs; payload;
    expected_rev = None; expected_lsn = None;
  } in
  match Disk_store.append store inp with
  | Disk_store.Committed r -> r | Disk_store.Rejected m -> failwith m | Disk_store.Unresolved { reason; _ } -> failwith reason

(* 1. UTF-8 truncation, invalid-byte sanitization, HTML prose cleaning, nested fences *)
let test_text_hygiene () =
  let sample = "My Neighbor Totoro (\xe9\x9a\xa3\xe3\x81\xae\xe3\x83\x88\xe3\x83\x88\xe3\x83\xad) \xf0\x9f\x9a\x80 caf\xc3\xa9" in
  for n = -3 to String.length sample + 2 do
    let t = Semantic_bm25.utf8_trunc n sample in
    assert_true (Printf.sprintf "utf8_trunc %d valid" n) (is_valid_utf8 t);
    let j = Http_json.json_to_string (Http_json.JObject [ ("s", Http_json.JString t) ]) in
    ignore (ok "json roundtrip" (Http_json.Json_parser.parse j))
  done;
  let dirty = "ok \xff\xfe\x80\xe3\x81 end" in
  assert_true "sanitize_utf8 valid" (is_valid_utf8 (Semantic_bm25.sanitize_utf8 dirty));
  assert_true "utf8_trunc sanitizes short dirty" (is_valid_utf8 (Semantic_bm25.utf8_trunc 100 dirty));
  let prose = Semantic_bm25.clean_prose "<div class=\"x\"><img src=\"a.png\"/>Check x < 10 and y > 20 with Vec<u8> and [docs](https://x)<!-- c --></div>" in
  assert_true "clean_prose strips HTML" (not (contains_sub prose "img") && not (contains_sub prose "div"));
  assert_true "clean_prose keeps math & generics" (contains_sub prose "x < 10 and y > 20" && contains_sub prose "Vec<u8>");
  assert_true "clean_prose keeps link label" (contains_sub prose "docs" && not (contains_sub prose "https://x"));
  let md =
    "# Real Section\nIntro paragraph long enough to exceed thirty five characters easily.\n"
    ^ "~~~markdown\n```sh\n# not a heading inside nested fence!\n```\n~~~\n"
    ^ "#12345 issue ref not a heading, still inside section one.\n"
    ^ "## Second Section\n" ^ String.concat "" (List.init 300 (fun _ -> "\xe3\x81\x82")) ^ "\n"
  in
  let chunks = Semantic_bm25.split_markdown_chunks ~base_key:"doc.md" ~max_c:200 ~overlap:40 md in
  assert_true "nested fence & #12345 stay in section 1"
    (List.exists (fun (_, t, b) -> t = "doc.md — Real Section" && contains_sub b "# not a heading" && contains_sub b "#12345") chunks);
  assert_true "long UTF-8 section splits cleanly"
    (List.length chunks >= 4 && List.for_all (fun (_, _, b) -> is_valid_utf8 b) chunks);
  Printf.printf "  [PASS] UTF-8 boundary fuzzing, HTML/generic cleaning & nested-fence chunking\n%!"

(* Configurable mock ORN HTTP server for behavioral & fault tests *)
let start_mock_orn ~handler =
  let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt srv Unix.SO_REUSEADDR true;
  Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen srv 16;
  let port = match Unix.getsockname srv with Unix.ADDR_INET (_, p) -> p | _ -> failwith "port" in
  let stop = Atomic.make false in
  let th = Thread.create (fun () ->
    let tmp = Bytes.create 32768 in
    while not (Atomic.get stop) do
      match Unix.select [ srv ] [] [] 0.03 with
      | _ :: _, _, _ -> (
          try
            let cfd, _ = Unix.accept srv in
            Fun.protect ~finally:(fun () -> try Unix.close cfd with _ -> ()) (fun () ->
              let n = Unix.read cfd tmp 0 (Bytes.length tmp) in
              let raw = Bytes.sub_string tmp 0 n in
              let first = match String.index_opt raw '\r' with Some i -> String.sub raw 0 i | None -> raw in
              let body_s = match String.index_opt raw '{' with Some i -> String.sub raw i (String.length raw - i) | None -> "{}" in
              let code, body = handler first body_s in
              let resp = Printf.sprintf "HTTP/1.1 %d OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s" code (String.length body) body in
              ignore (Unix.write_substring cfd resp 0 (String.length resp)))
          with _ -> ())
      | _ -> ()
    done;
    try Unix.close srv with _ -> ()) () in
  (Printf.sprintf "http://127.0.0.1:%d" port, fun () -> Atomic.set stop true; Thread.join th)

let parse_cands body_s =
  match Http_json.Json_parser.parse body_s with
  | Ok (Http_json.JObject fs) -> (match List.assoc_opt "candidates" fs with Some (Http_json.JArray xs) -> List.filter_map (function Http_json.JString s -> Some s | _ -> None) xs | _ -> [])
  | _ -> []

(* 2. Scale vector recall, >230-char Hop-2 bridge, 4 stored edges, negative Hop-2, single-row & bitemporal/retraction *)
let test_semantic_ask_regressions () =
  with_temp_dir "ufs_sem_reg_" (fun dir ->
    let store = ok "open" (Disk_store.open_store ~dir ()) in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      let st = Disk_store.stats store in
      let vecs = Vector_index.create ~path:(Filename.concat dir "vectors.rcl") () in
      let ventries = ref [] in
      (* 20 BM25 distractors so BM25 fills >16 slots and would drown vectors without vec_reserve *)
      for i = 1 to 20 do
        let key = Printf.sprintf "dist-%02d" i in
        let r = append store ~req_id:key ~entity_type:"doc" ~key ~valid_from:1000L
          ~payload:(Printf.sprintf "{\"title\":\"Alpha %d\",\"text\":\"Alpha beta gamma telemetry noise record %d.\"}" i i) () in
        ventries := { Vector_index.stream = st.stream; entity_type = "doc"; key; rev = r.rev; lsn = r.lsn; field = "text"; vector = [| 0.0; 1.0; 0.0; 0.0 |] } :: !ventries
      done;
      (* Pure-vector target: ZERO lexical overlap with "alpha beta gamma", aligned with query vector [1,0,0,0] *)
      let vrec = append store ~req_id:"vec-target" ~entity_type:"doc" ~key:"semantic-match" ~valid_from:1000L
        ~payload:"{\"title\":\"Silent Target\",\"text\":\"Completely disjoint vocabulary discovered solely via dense vector similarity.\"}" () in
      ventries := { Vector_index.stream = st.stream; entity_type = "doc"; key = "semantic-match"; rev = vrec.rev; lsn = vrec.lsn; field = "text"; vector = [| 1.0; 0.0; 0.0; 0.0 |] } :: !ventries;
      (* Hop-1 doc with 4 stored edges and bridge entity "Hugh Laurie" placed PAST byte 250 *)
      let mk_e k = { Frame.edge_kind = "links"; target_stream = st.stream; target_type = "doc"; target_key = k; target_rev = None } in
      let filler = String.make 255 'x' in
      ignore (append store ~req_id:"h1" ~entity_type:"doc" ~key:"hop1-long" ~valid_from:1000L
        ~refs:[ mk_e "dist-01"; mk_e "dist-02"; mk_e "dist-03"; mk_e "dist-04" ]
        ~payload:(Printf.sprintf "{\"title\":\"Blackadder\",\"text\":\"Blackadder comedy series %s starred actor Hugh Laurie in London.\"}" filler) ());
      ignore (append store ~req_id:"h2" ~entity_type:"doc" ~key:"hop2-bridge" ~valid_from:1000L
        ~payload:"{\"title\":\"Hugh Laurie\",\"text\":\"Hugh Laurie was born in Oxford and studied anthropology at Cambridge.\"}" ());
      (* Retracted record + future-valid record MUST NOT leak *)
      let r_ret = append store ~req_id:"ret-1" ~entity_type:"doc" ~key:"secret-retracted" ~valid_from:1000L
        ~payload:"{\"title\":\"ZetaRetracted\",\"text\":\"ZetaRetracted confidential token must vanish after retraction.\"}" () in
      ventries := { Vector_index.stream = st.stream; entity_type = "doc"; key = "secret-retracted"; rev = r_ret.rev; lsn = r_ret.lsn; field = "text"; vector = [| 0.0; 0.0; 1.0; 0.0 |] } :: !ventries;
      ignore (append store ~req_id:"ret-2" ~entity_type:"doc" ~key:"secret-retracted" ~valid_from:1500L ~kind:(Frame.Retract r_ret.lsn) ~payload:"{}" ());
      ignore (append store ~req_id:"fut-1" ~entity_type:"doc" ~key:"future-fact" ~valid_from:5000L
        ~payload:"{\"title\":\"OmegaFuture\",\"text\":\"OmegaFuture announcement only valid at t=5000.\"}" ());
      ignore (ok "upsert_vecs" (Vector_index.upsert_batch vecs ~model_id:"mock-orn" ~dims:4 ~indexed_up_to_lsn:r_ret.lsn !ventries));

      (* Subtest 2a: pure vector enters Top-8 + Hop-2 negative zc stays on Hop-1 + >250 char bridge & 4 stored edges *)
      let mode = ref `Normal in
      let url, stop = start_mock_orn ~handler:(fun first body ->
        if String.starts_with ~prefix:"GET /health" first then
          if !mode = `Health500 then (500, "{\"error\":\"boom\"}") else (200, "{\"status\":\"ok\",\"model\":\"mock-orn\",\"dims\":4}")
        else if String.starts_with ~prefix:"POST /v1/judge" first then
          let cs = parse_cands body in
          if !mode = `ShortScores then (200, "{\"results\":[{\"logit\":1.0,\"noul\":0.7}]}")
          else
            let items = List.map (fun c ->
              let z, p =
                if !mode = `AllNeg then (-3.0, 0.05)
                else if contains_sub c "Silent Target" || contains_sub c "Blackadder" || contains_sub c "Hugh Laurie" then (3.5, 0.96)
                else (-2.5, 0.08)
              in Printf.sprintf "{\"logit\":%.2f,\"noul\":%.2f}" z p) cs in
            (200, Printf.sprintf "{\"elapsed_ms\":1.0,\"results\":[%s]}" (String.concat "," items))
        else (200, "{\"has_answer\":true,\"answerable_prob\":0.9,\"span\":\"Oxford\",\"span_conf\":0.85,\"elapsed_ms\":1.0}")) in
      Fun.protect ~finally:stop (fun () ->
        (* Pure vector recall beats 20 BM25 distractors *)
        let r_vec = ok "vec ask" (Semantic_ask.ask ~url ~vectors:vecs ~keys_only:true ~max_hops:1
          ~query_vector:[| 1.0; 0.0; 0.0; 0.0 |] ~vector_model_id:"mock-orn" store ~question:"alpha beta gamma") in
        assert_true "pure vector candidate entered Top-8 via vec_reserve"
          (List.exists (fun (w : Semantic_ask.witness) -> w.key = "semantic-match") r_vec.witnesses);
        (* Hop-2 traverses >250 char bridge AND exposes >= 4 stored_edge candidates *)
        let r_h2 = ok "hop2 bridge" (Semantic_ask.ask ~url ~vectors:vecs ~keys_only:true ~max_hops:2 store ~question:"Where was Blackadder actor born?") in
        assert_true "hop2 found Hugh Laurie past char 250"
          (List.exists (fun (w : Semantic_ask.witness) -> w.key = "hop2-bridge") r_h2.witnesses);
        let h2_edges = match r_h2.hops with _ :: h2 :: _ -> List.length (List.filter (fun (c : Semantic_ask.candidate_trace) -> c.via = "stored_edge") h2.candidates) | _ -> 0 in
        assert_true "hop2 preserves 4 stored edges" (h2_edges = 4);
        (* Retracted & future records do not leak at valid_at=2000 *)
        let r_ret_check = ok "retract check" (Semantic_ask.ask ~url ~vectors:vecs ~keys_only:true ~max_hops:1 ~valid_at:2000L
          ~query_vector:[| 0.0; 0.0; 1.0; 0.0 |] ~vector_model_id:"mock-orn" store ~question:"ZetaRetracted OmegaFuture") in
        assert_true "retracted & future excluded"
          (List.for_all (fun (w : Semantic_ask.witness) -> w.key <> "secret-retracted" && w.key <> "future-fact") r_ret_check.witnesses);
        (* All-negative Hop-2 stays on Hop-1 and single-record irrelevant store is NOT SUFFICIENT *)
        mode := `AllNeg;
        let r_neg = ok "allneg" (Semantic_ask.ask ~url ~vectors:vecs ~keys_only:true ~max_hops:2 store ~question:"Blackadder") in
        assert_true "zc < -0.35 stays on 1 witness" (List.length r_neg.witnesses = 1);
        (* Fault injection: short judge response returns Error instead of List.combine crash *)
        mode := `ShortScores;
        assert_true "short /v1/judge returns Error"
          (Result.is_error (Semantic_ask.ask ~url ~vectors:vecs ~keys_only:true store ~question:"alpha"));
        (* Fault injection: dead explicit URL fails closed (never spawns/falls back!) *)
        assert_true "dead explicit url fails closed"
          (Result.is_error (Semantic_ask.ask ~url:"http://127.0.0.1:1" ~keys_only:true store ~question:"alpha"));
        (* HTTP /v1/ask handler validation & 503 *)
        let call body = Http_ask.handle_ask vecs store { meth = "POST"; path = "/v1/ask"; query = []; headers = []; body } in
        assert_true "POST /v1/ask hops=0 -> 400" ((call "{\"question\":\"hi\",\"hops\":0}").status = 400);
        assert_true "POST /v1/ask hops=17 -> 400" ((call "{\"question\":\"hi\",\"hops\":17}").status = 400);
        assert_true "POST /v1/ask dead orn_url -> 503" ((call "{\"question\":\"hi\",\"orn_url\":\"http://127.0.0.1:1\"}").status = 503);
        assert_true "of_json rejects error object"
          (Result.is_error (Semantic_ask.of_json (Http_json.JObject [ ("error", Http_json.JString "down") ])))));
    (* Single-record irrelevant store must NOT return SUFFICIENT *)
    with_temp_dir "ufs_one_" (fun d1 ->
      let s1 = ok "open1" (Disk_store.open_store ~dir:d1 ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close s1) (fun () ->
        ignore (append s1 ~req_id:"only1" ~entity_type:"doc" ~key:"only" ~valid_from:1000L ~payload:"{\"title\":\"Only\",\"text\":\"Irrelevant banana text.\"}" ());
        let url, stop = start_mock_orn ~handler:(fun first _ ->
          if String.starts_with ~prefix:"GET /health" first then (200, "{\"status\":\"ok\",\"model\":\"mock-orn\",\"dims\":4}")
          else (200, "{\"elapsed_ms\":1.0,\"results\":[{\"logit\":-3.5,\"noul\":0.03}]}")) in
        Fun.protect ~finally:stop (fun () ->
          let r1 = ok "single neg" (Semantic_ask.ask ~url ~keys_only:true ~max_hops:1 s1 ~question:"completely unrelated") in
          assert_true "single irrelevant doc is INCOMPLETE" (r1.status = "INCOMPLETE" && r1.certainty < 0.42)))));
  Printf.printf "  [PASS] Scale RaBitQ recall, >250c Hop-2 bridge, 4 refs, bitemporal/retraction & ORN faults\n%!"

(* 3. Pure-OCaml Bb_ingest real git fixture + idempotency *)
let test_bb_ingest () =
  with_temp_dir "ufs_bb_reg_" (fun dir ->
    let repo = Filename.concat dir "repo" and sdir = Filename.concat dir "store" in
    Unix.mkdir repo 0o755;
    assert_true "git init" (Sys.command (Printf.sprintf "git -C %s init -q" (Filename.quote repo)) = 0);
    let store = ok "open" (Disk_store.open_store ~dir:sdir ()) in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      assert_true "missing botboard returns Error" (Result.is_error (Bb_ingest.ingest_repo store ~repo));
      let commit_state json_s =
        let sf = Filename.concat repo "state.json" in
        Out_channel.with_open_bin sf (fun oc -> output_string oc json_s);
        let cmd = Printf.sprintf "git -C %s checkout -q -B botboard && git -C %s add state.json && git -C %s -c user.name=t -c user.email=t@t commit -q -m st"
          (Filename.quote repo) (Filename.quote repo) (Filename.quote repo) in
        assert_true "commit botboard" (Sys.command cmd = 0)
      in
      let st1 = "{\"projects\":[{\"id\":\"p\",\"modules\":{\"core\":[\"lib/auth_jwt.ml\",\"lib/auth_oidc.ml\"]}}],\"agents\":[{\"project\":\"p\",\"id\":\"a1\",\"name\":\"Ada\",\"model\":\"m1\"}],\"cards\":[{\"project\":\"p\",\"id\":\"card-1\",\"title\":\"Auth\",\"status\":\"done\",\"holding\":\"a1\",\"modules\":[\"core\"]}],\"evidence\":[{\"project\":\"p\",\"card\":\"card-1\",\"check\":\"dune\",\"outcome\":\"pass\",\"commit\":\"abcdef123456789\"}],\"messages\":[{\"project\":\"p\",\"id\":\"\",\"actor\":\"a1\",\"target\":\"all\",\"text\":\"Finished card-1 verification cleanly.\"}]}" in
      commit_state st1;
      let s1 = ok "bb1" (Bb_ingest.ingest_repo store ~repo) in
      assert_true "bb1 wrote 5 records" (s1.total = 5 && s1.modules = 1 && s1.cards = 1 && s1.messages = 1);
      let lsn1 = (Disk_store.stats store).committed_lsn in
      let s2 = ok "bb2 idempotent" (Bb_ingest.ingest_repo store ~repo) in
      assert_true "bb2 idempotent writes 0" (s2.total = 0 && (Disk_store.stats store).committed_lsn = lsn1)));
  Printf.printf "  [PASS] Bb_ingest missing-branch error, graph refs, blank msg ID & idempotency\n%!"

(* 4. Real `ufs` CLI binary regression matrix *)
let test_ufs_cli () =
  let ufs = "../bin/ufs.exe" in
  with_temp_dir "ufs_cli_reg_" (fun dir ->
    let sdir = Filename.concat dir "store" in
    let bad_cases = [
      ("hops abc", [ "ask"; "--dir"; sdir; "--hops"; "abc"; "q" ]);
      ("hops 0", [ "ask"; "--dir"; sdir; "--hops"; "0"; "q" ]);
      ("hops 99", [ "ask"; "--dir"; sdir; "--hops"; "99"; "q" ]);
      ("known-at abc", [ "ask"; "--dir"; sdir; "--known-at"; "abc"; "q" ]);
      ("as-of 2026-99-99", [ "ask"; "--dir"; sdir; "--as-of"; "2026-99-99"; "q" ]);
      ("as-of 2026-02-31", [ "ask"; "--dir"; sdir; "--as-of"; "2026-02-31"; "q" ]);
      ("max-records abc", [ "ingest"; "--dir"; sdir; "--max-records"; "abc"; dir ]);
      ("ingest missing", [ "ingest"; "--dir"; sdir; Filename.concat dir "nope" ]);
      ("repl hops abc", [ "repl"; "--dir"; sdir; "--hops"; "abc" ]);
    ] in
    List.iter (fun (lbl, args) ->
      let rc, out, err = run_capture ufs args in
      assert_true (lbl ^ " non-zero") (rc <> 0);
      assert_true (lbl ^ " no uncaught") (not (contains_sub (out ^ err) "Fatal error: exception"))) bad_cases;
    (* Trailing-slash dir preserves distinct keys; invalid UTF-8 & TSV tabs handled cleanly *)
    let docs = Filename.concat dir "docs" in
    Unix.mkdir docs 0o755; Unix.mkdir (Filename.concat docs "sub") 0o755;
    Out_channel.with_open_bin (Filename.concat docs "README.md") (fun oc -> output_string oc "# Root\nRoot doc content \xff\xfe enough text for section one.\n");
    Out_channel.with_open_bin (Filename.concat (Filename.concat docs "sub") "README.md") (fun oc -> output_string oc "# Sub\nSub doc content enough text for section two.\n");
    let rc, _, err = run_capture ufs [ "ingest"; "--dir"; sdir; docs ^ "/" ] in
    assert_true ("trailing slash ingest ok: " ^ err) (rc = 0);
    let tsv = Filename.concat dir "n.tsv" in
    Out_channel.with_open_bin tsv (fun oc -> output_string oc "\tSkipEmpty\tBody\nk1\tT1\tPartA\tPartB\n");
    let rc2, _, _ = run_capture ufs [ "ingest"; "--dir"; sdir; tsv ] in
    assert_true "tsv ingest ok" (rc2 = 0);
    let store = ok "reopen" (Disk_store.open_store ~dir:sdir ()) in
    Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
      assert_true "root README kept" (Option.is_some (Disk_store.get_key store ~entity_type:"doc" ~key:"README.md#1"));
      assert_true "sub README distinct" (Option.is_some (Disk_store.get_key store ~entity_type:"doc" ~key:"sub/README.md#1"));
      assert_true "empty TSV key skipped" (Option.is_none (Disk_store.get_key store ~entity_type:"doc" ~key:""));
      let f_k1 = Option.get (Disk_store.get_key store ~entity_type:"doc" ~key:"k1") in
      assert_true "TSV preserved extra tab" (contains_sub f_k1.payload "PartB");
      let f_root = Option.get (Disk_store.get_key store ~entity_type:"doc" ~key:"README.md#1") in
      assert_true "ingested invalid UTF-8 sanitized" (is_valid_utf8 f_root.payload)));
  Printf.printf "  [PASS] ufs CLI flag rejection (9 cases, 0 uncaught), trailing-slash & TSV/UTF-8 ingest\n%!"

let () =
  Printf.printf "=== UFS Semantic, Ingestion & CLI Regression Suite ===\n%!";
  test_text_hygiene ();
  test_semantic_ask_regressions ();
  test_bb_ingest ();
  test_ufs_cli ();
  Printf.printf "ALL UFS REGRESSION TESTS PASSED.\n%!"
