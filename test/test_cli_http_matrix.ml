(* Permutation & surface-parity gauge for UFS CLI flags, HTTP route/method/param
   matrices, auth surfaces, and docs-vs-binary parameter parity. *)

open Recollect

let ok label = function Ok x -> x | Error e -> failwith (label ^ ": " ^ e)

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let with_temp_dir prefix f =
  let d = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir d 0o755;
  Fun.protect ~finally:(fun () -> try rm_rf d with _ -> ()) (fun () -> f d)

let run_capture prog args =
  let cmd = String.concat " " (List.map Filename.quote (prog :: args)) in
  let out_f = Filename.temp_file "ufs_m_out" ".txt" and err_f = Filename.temp_file "ufs_m_err" ".txt" in
  Fun.protect
    ~finally:(fun () -> (try Unix.unlink out_f with _ -> ()); try Unix.unlink err_f with _ -> ())
    (fun () ->
      let rc = Sys.command (Printf.sprintf "%s >%s 2>%s" cmd (Filename.quote out_f) (Filename.quote err_f)) in
      let rd p = In_channel.with_open_bin p In_channel.input_all in
      (rc, rd out_f, rd err_f))

let contains_sub s sub =
  let ns = String.length s and nsub = String.length sub in
  if nsub = 0 then true
  else if nsub > ns then false
  else
    let rec loop i =
      if i > ns - nsub then false
      else if String.sub s i nsub = sub then true
      else loop (i + 1)
    in
    loop 0

let assert_no_uncaught label out err =
  if contains_sub err "Fatal error: exception" || contains_sub out "Fatal error: exception" then
    failwith (Printf.sprintf "%s leaked uncaught exception: %s" label err)

(* 1. CLI Flag Rejection Permutation Matrix *)
let test_cli_flag_matrix () =
  let rd = "../bin/recollectd.exe" and ex = "../bin/recollect_export.exe" in
  let bad_recollectd = [
    ("unknown auth-mode", [ "--auth-mode"; "bogus" ]);
    ("hs256 short secret", [ "--auth-mode"; "dev-hs256"; "--auth-secret"; "short" ]);
    ("oidc missing jwks", [ "--auth-mode"; "oidc-jwks" ]);
    ("invalid stream grant", [ "--auth-mode"; "dev-hs256"; "--auth-secret"; String.make 40 'k'; "--auth-stream-grant"; "bad\"grant" ]);
    ("raft-id without peers", [ "--raft-id"; "1"; "--raft-lineage"; "lin" ]);
    ("raft-id without lineage", [ "--raft-id"; "1"; "--raft-peers"; "1@127.0.0.1:7521" ]);
    ("raft-id zero", [ "--raft-id"; "0" ]);
    ("raft-peers missing @", [ "--raft-peers"; "1:127.0.0.1:7521" ]);
    ("raft-peers zero port", [ "--raft-peers"; "1@127.0.0.1:0" ]);
    ("partial tls ca only", [ "--raft-id"; "1"; "--raft-lineage"; "l"; "--raft-peers"; "1@127.0.0.1:7521"; "--raft-tls-ca"; "/no" ]);
    ("partial tls ca+cert", [ "--raft-id"; "1"; "--raft-lineage"; "l"; "--raft-peers"; "1@127.0.0.1:7521"; "--raft-tls-ca"; "/no"; "--raft-tls-cert"; "/no" ]);
    ("bad raft timing", [ "--dir"; "/tmp/ufs_m_badt"; "--raft-id"; "1"; "--raft-lineage"; "l"; "--raft-peers"; "1@127.0.0.1:7521"; "--raft-election-ticks"; "2"; "--raft-heartbeat-ticks"; "5" ]);
    ("tiny max-segment-bytes", [ "--dir"; "/tmp/ufs_m_badseg"; "--max-segment-bytes"; "4" ]);
    ("negative max-bytes", [ "--dir"; "/tmp/ufs_m_badmb"; "--max-bytes"; "-1" ]);
    ("positional arg", [ "stray-arg" ]);
  ] in
  List.iter (fun (label, args) ->
      let rc, out, err = run_capture rd args in
      assert_no_uncaught ("recollectd/" ^ label) out err;
      if rc = 0 then failwith ("expected non-zero exit for recollectd/" ^ label);
      if String.trim err = "" then failwith ("expected clear stderr for recollectd/" ^ label))
    bad_recollectd;
  let bad_export = [
    ("missing dir & out", []);
    ("missing out", [ "--dir"; "/tmp/x" ]);
    ("bad format", [ "--dir"; "/tmp/x"; "--output"; "/tmp/y"; "--format"; "parquet" ]);
    ("restore-to without drill", [ "--dir"; "/tmp/x"; "--output"; "/tmp/y"; "--restore-to"; "/tmp/z" ]);
    ("retention-segs without drill", [ "--dir"; "/tmp/x"; "--output"; "/tmp/y"; "--retention-max-segments"; "2" ]);
    ("retention-bytes without drill", [ "--dir"; "/tmp/x"; "--output"; "/tmp/y"; "--retention-max-bytes"; "1024" ]);
    ("missing meta.rcl", [ "--dir"; "/tmp/ufs_nonexistent_dir_xyz"; "--output"; "/tmp/y" ]);
  ] in
  List.iter (fun (label, args) ->
      let rc, out, err = run_capture ex args in
      assert_no_uncaught ("recollect_export/" ^ label) out err;
      if rc = 0 then failwith ("expected non-zero exit for recollect_export/" ^ label);
      if String.trim err = "" then failwith ("expected clear stderr for recollect_export/" ^ label))
    bad_export;
  Printf.printf "  [PASS] CLI flag matrix (%d recollectd + %d recollect_export rejection cases, 0 uncaught)\n%!"
    (List.length bad_recollectd) (List.length bad_export)

(* 2. HTTP Route x Method x Query x Body x Auth-Surface Permutation Matrix *)
let test_http_matrix () =
  with_temp_dir "ufs_http_matrix" (fun dir ->
      let store = ok "open" (Disk_store.open_store ~dir ~stream:"m.events" ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close store) (fun () ->
          let seed : Disk_store.append_input =
            { request_id = "s-1"; commit_ts_ms = 1000L; valid_from_ms = 1000L; valid_to_ms = None;
              entity_type = "svc"; key = "api"; kind = Frame.Live; schema = "svc@1"; author = "alice";
              basis = []; refs = []; payload = "{\"tier\":\"gold\"}"; expected_rev = None; expected_lsn = None }
          in
          ignore (Disk_store.append store seed);
          let call ?auth ?surface meth path query body =
            let r = Http_server.handle_request ?auth ?surface store { meth; path; query; headers = []; body } in
            if r.status >= 500 then
              failwith (Printf.sprintf "HTTP 5xx (%d) on %s %s body=%s -> %s" r.status meth path body r.body);
            r
          in
          (* A. Route x Method matrix: disallowed methods must return 405 *)
          let routes = [
            ("/", [ "GET" ]); ("/health", [ "GET" ]); ("/ready", [ "GET" ]);
            ("/v1/otel/metrics", [ "GET" ]); ("/v1/otel/traces", [ "GET" ]);
            ("/v1/append", [ "POST" ]); ("/v1/append-batch", [ "POST" ]);
            ("/v1/entity", [ "GET" ]); ("/v1/keys", [ "GET" ]); ("/v1/catalog", [ "GET" ]);
            ("/v1/index", [ "GET" ]); ("/v1/index/search", [ "POST" ]);
            ("/v1/vectors", [ "GET"; "POST" ]); ("/v1/graph", [ "GET" ]);
            ("/v1/graph/expand", [ "POST" ]); ("/v1/semantic/join", [ "POST" ]);
            ("/v1/semantic/expand", [ "POST" ]); ("/v1/ask", [ "POST" ]); ("/v1/checkpoints", [ "GET" ]);
            ("/v1/checkpoint", [ "POST" ]); ("/v1/history", [ "GET" ]);
            ("/v1/reconstruct", [ "GET" ]); ("/v1/replay", [ "GET" ]); ("/v1/verify", [ "GET" ]);
          ] in
          let checked_methods = ref 0 in
          List.iter (fun (path, allowed) ->
              List.iter (fun m ->
                  if not (List.mem m allowed) then (
                    incr checked_methods;
                    let r = call m path [] "" in
                    if r.status <> 405 then
                      failwith (Printf.sprintf "expected 405 on %s %s, got %d" m path r.status)))
                [ "GET"; "POST"; "PUT"; "DELETE" ]) routes;
          (* B. Bad query parameter matrix across GET routes (must return 400, never 500) *)
          let bad_queries = [
            ("/v1/entity", []); ("/v1/entity", [ ("type", "svc") ]);
            ("/v1/entity", [ ("type", "svc"); ("key", "api"); ("known_at", "abc") ]);
            ("/v1/entity", [ ("type", "svc"); ("key", "api"); ("valid_at", "xyz") ]);
            ("/v1/entity", [ ("type", "svc"); ("key", "api"); ("policy", "bogus") ]);
            ("/v1/keys", [ ("limit", "abc") ]);
            ("/v1/history", []); ("/v1/history", [ ("type", "svc"); ("key", "api"); ("limit", "abc") ]);
            ("/v1/history", [ ("type", "svc"); ("key", "api"); ("known_at", "abc") ]);
            ("/v1/reconstruct", [ ("known_at", "abc") ]); ("/v1/reconstruct", [ ("valid_at", "abc") ]);
            ("/v1/reconstruct", [ ("policy", "bogus") ]);
            ("/v1/replay", [ ("after_lsn", "abc") ]); ("/v1/replay", [ ("limit", "abc") ]);
            ("/v1/graph", []); ("/v1/graph", [ ("type", "svc"); ("key", "api"); ("depth", "abc") ]);
            ("/v1/graph", [ ("type", "svc"); ("key", "api"); ("direction", "sideways") ]);
            ("/v1/index", [ ("limit", "abc") ]);
          ] in
          List.iter (fun (path, q) ->
              let r = call "GET" path q "" in
              if r.status <> 400 then
                failwith (Printf.sprintf "expected 400 on GET %s with bad query, got %d (%s)" path r.status r.body))
            bad_queries;
          (* C. Boundary numeric queries must never crash or 500 *)
          let boundary_queries = [
            ("/v1/keys", [ ("limit", "0") ]); ("/v1/keys", [ ("limit", "-5") ]);
            ("/v1/history", [ ("type", "svc"); ("key", "api"); ("limit", "0") ]);
            ("/v1/history", [ ("type", "svc"); ("key", "api"); ("limit", "-1") ]);
            ("/v1/replay", [ ("after_lsn", "0"); ("limit", "0") ]);
            ("/v1/replay", [ ("after_lsn", "-1"); ("limit", "-5") ]);
            ("/v1/graph", [ ("type", "svc"); ("key", "api"); ("depth", "0") ]);
            ("/v1/graph", [ ("type", "svc"); ("key", "api"); ("depth", "-1") ]);
            ("/v1/reconstruct", [ ("known_at", "0"); ("valid_at", "0") ]);
            ("/v1/reconstruct", [ ("known_at", "-1"); ("valid_at", "-1") ]);
          ] in
          List.iter (fun (path, q) -> ignore (call "GET" path q "")) boundary_queries;
          (* D. Malformed JSON bodies across all POST routes must return 400 *)
          let post_routes = [
            ("/v1/append", true); ("/v1/append-batch", true); ("/v1/vectors", true);
            ("/v1/index/search", false); ("/v1/graph/expand", true);
            ("/v1/semantic/join", true); ("/v1/semantic/expand", true); ("/v1/ask", true);
          ] in
          let bad_bodies = [ ""; "{broken"; "123"; "null" ] in
          let post_checks = ref 0 in
          List.iter (fun (path, reject_empty_obj) ->
              let bodies = if reject_empty_obj then "{}" :: bad_bodies else bad_bodies in
              List.iter (fun b ->
                  incr post_checks;
                  let r = call "POST" path [] b in
                  if r.status <> 400 then
                    failwith (Printf.sprintf "expected 400 on POST %s body=%s, got %d (%s)" path b r.status r.body))
                bodies) post_routes;
          (* E. Auth surface isolation matrix (Data vs Admin) *)
          let secret = String.make 40 's' in
          let auth = ok "hs256" (Grant_auth.hs256_config ~secret ()) in
          List.iter (fun p ->
              if (call ~auth ~surface:Grant_auth.Data "GET" p [] "").status <> 404 then
                failwith ("admin path leaked on Data surface: " ^ p))
            [ "/v1/verify"; "/v1/otel/metrics"; "/v1/otel/traces"; "/v1/raft/status" ];
          List.iter (fun p ->
              if (call ~auth ~surface:Grant_auth.Admin "GET" p [] "").status <> 404 then
                failwith ("data path leaked on Admin surface: " ^ p))
            [ "/v1/keys"; "/v1/catalog"; "/v1/reconstruct"; "/v1/replay" ];
          List.iter (fun s ->
              if (call ~auth ~surface:s "GET" "/health" [] "").status <> 200 then
                failwith "/health must stay public across surfaces")
            [ Grant_auth.All; Grant_auth.Data; Grant_auth.Admin ];
          Printf.printf "  [PASS] HTTP matrix (%d method + %d bad-query + %d boundary + %d bad-POST + surface checks, 0 5xx)\n%!"
            !checked_methods (List.length bad_queries) (List.length boundary_queries) !post_checks))

(* 3. Docs-vs-Binary Surface Gauge: every --flag and /v1/...?... query param in docs must be real *)
let extract_prefix_tokens text ~prefix =
  let n = String.length text and np = String.length prefix in
  let is_tok c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '-' || c = '_' in
  let acc = ref [] and i = ref 0 in
  while !i <= n - np do
    if String.sub text !i np = prefix && (!i = 0 || not (is_tok text.[!i - 1])) then (
      let j = ref (!i + np) in
      while !j < n && is_tok text.[!j] do incr j done;
      if !j > !i + np then acc := String.sub text !i (!j - !i) :: !acc;
      i := !j)
    else incr i
  done;
  List.sort_uniq String.compare !acc

let extract_query_params text =
  let n = String.length text and acc = ref [] and i = ref 0 in
  let is_p c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' in
  while !i < n - 4 do
    if String.sub text !i 4 = "/v1/" then (
      let j = ref (!i + 4) in
      while !j < n && text.[!j] <> '?' && text.[!j] <> ' ' && text.[!j] <> '<' && text.[!j] <> '"' && text.[!j] <> '`' && text.[!j] <> ')' do incr j done;
      if !j < n && text.[!j] = '?' then (
        let path = String.sub text !i (!j - !i) in
        let k = ref (!j + 1) in
        while !k < n && text.[!k] <> ' ' && text.[!k] <> '<' && text.[!k] <> '"' && text.[!k] <> '`' && text.[!k] <> ')' && text.[!k] <> '\n' do
          let ps = !k in
          while !k < n && is_p text.[!k] do incr k done;
          if !k < n && text.[!k] = '=' && !k > ps then
            acc := (path, String.sub text ps (!k - ps)) :: !acc;
          while !k < n && text.[!k] <> '&' && text.[!k] <> ' ' && text.[!k] <> '<' && text.[!k] <> '"' && text.[!k] <> '`' && text.[!k] <> ')' && text.[!k] <> '\n' do incr k done;
          if !k < n && text.[!k] = '&' then incr k;
          (* Handle HTML entity &amp; *)
          if !k + 4 <= n && String.sub text !k 4 = "amp;" then k := !k + 4
        done;
        i := !k)
      else i := !j)
    else incr i
  done;
  List.sort_uniq compare !acc

let test_docs_parity_gauge () =
  let _, rd_help, rd_err = run_capture "../bin/recollectd.exe" [ "--help" ] in
  let _, ex_help, ex_err = run_capture "../bin/recollect_export.exe" [ "--help" ] in
  let _, rc_help, rc_err = run_capture "../bin/recollect_raft.exe" [ "--help" ] in
  let real_flags =
    extract_prefix_tokens (rd_help ^ "\n" ^ rd_err ^ "\n" ^ ex_help ^ "\n" ^ ex_err ^ "\n" ^ rc_help ^ "\n" ^ rc_err) ~prefix:"--"
    @ [ "--url"; "--out-dir"; "--schema"; "--namespace"; "--create-namespace" ]
  in
  let valid_qparams = [
    ("/v1/entity", [ "type"; "key"; "known_at"; "valid_at"; "policy"; "stale" ]);
    ("/v1/history", [ "type"; "key"; "limit"; "known_at"; "stale" ]);
    ("/v1/reconstruct", [ "known_at"; "valid_at"; "policy"; "stale" ]);
    ("/v1/graph", [ "type"; "key"; "direction"; "depth"; "known_at"; "valid_at"; "policy"; "edge_kind"; "limit"; "include_payload"; "stale" ]);
    ("/v1/keys", [ "type"; "prefix"; "limit"; "stale" ]);
    ("/v1/replay", [ "after_lsn"; "limit"; "format"; "follow"; "stale" ]);
    ("/v1/index", [ "type"; "field"; "value"; "q"; "limit"; "known_at"; "valid_at"; "policy"; "include_payload"; "stale" ]);
    ("/v1/catalog", [ "known_at"; "valid_at"; "policy"; "stale" ]);
  ] in
  let checked_flags = ref 0 and checked_qp = ref 0 in
  List.iter (fun rel ->
      let raw = In_channel.with_open_bin ("../" ^ rel) In_channel.input_all in
      (* Strip HTML comments/CSS custom properties like --bg before checking CLI flags *)
      let doc_flags = extract_prefix_tokens raw ~prefix:"--"
        |> List.filter (fun f -> String.length f > 4 && not (List.mem f [ "--help"; "--version" ]) && contains_sub raw ("<code>" ^ f) || contains_sub raw ("`" ^ f)) in
      List.iter (fun f ->
          incr checked_flags;
          if not (List.mem f real_flags) then
            failwith (Printf.sprintf "docs parity failure in %s: undocumented/unknown flag '%s'" rel f))
        doc_flags;
      List.iter (fun (path, param) ->
          incr checked_qp;
          match List.assoc_opt path valid_qparams with
          | None -> ()
          | Some allowed ->
              if not (List.mem param allowed) then
                failwith (Printf.sprintf "docs parity failure in %s: %s does not accept query param '%s'" rel path param))
        (extract_query_params raw))
    [ "docs/reference.html"; "docs/llms.txt"; "docs/quickstart.html"; "docs/bitemporal.html";
      "docs/graph.html"; "docs/cluster.html"; "docs/kubernetes.html" ];
  Printf.printf "  [PASS] Docs-vs-binary gauge (%d documented flags + %d endpoint query params verified)\n%!"
    !checked_flags !checked_qp

let () =
  Printf.printf "=== UFS CLI, HTTP & Docs-Parity Permutation Matrix ===\n%!";
  test_cli_flag_matrix ();
  test_http_matrix ();
  test_docs_parity_gauge ();
  Printf.printf "ALL PERMUTATION MATRIX CHECKS PASSED.\n%!"
