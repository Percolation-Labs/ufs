(* Operational Raft verification: /ready, OpenTelemetry OTLP metrics & traces
   (pull inspection + live OTLP/HTTP JSON push), persistent peer endpoints,
   concurrent identical-request_id waiters, and configurable Raft timers. *)

open Recollect

let fail msg = Printf.eprintf "FAIL: %s\n%!" msg; exit 1
let check msg cond = if not cond then fail msg

let mk_tmp prefix =
  let base = Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "%s-%d-%06x" prefix (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir base 0o755; base

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let contains hay needle =
  let hl = String.length hay and nl = String.length needle in
  if nl = 0 then true else if nl > hl then false
  else let rec loop i = i + nl <= hl && (String.sub hay i nl = needle || loop (i + 1)) in loop 0

let req ?(headers = []) ?(body = "") meth path =
  { Http_server.meth; path; query = []; headers; body }

let free_ports n =
  let fds = List.init n (fun _ ->
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)); fd) in
  let ps = List.map (fun fd -> match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> fail "no port") fds in
  List.iter Unix.close fds; ps

let start_mock_otlp_collector () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen fd 16;
  let port = match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
  let stop = ref false and mu = Mutex.create () in
  let metrics_seen = ref [] and traces_seen = ref [] in
  let th =
    Thread.create
      (fun () ->
        while not !stop do
          match Unix.select [ fd ] [] [] 0.05 with
          | [], _, _ -> ()
          | _ :: _, _, _ -> (
              match Unix.accept fd with
              | cfd, _ ->
                  Fun.protect ~finally:(fun () -> try Unix.close cfd with _ -> ()) (fun () ->
                      Unix.setsockopt_float cfd Unix.SO_RCVTIMEO 1.0;
                      let buf = Bytes.create 16384 in
                      let n = try Unix.read cfd buf 0 16384 with _ -> 0 in
                      let raw = Bytes.sub_string buf 0 n in
                      Mutex.lock mu;
                      if contains raw "POST /v1/metrics " then metrics_seen := raw :: !metrics_seen;
                      if contains raw "POST /v1/traces " then traces_seen := raw :: !traces_seen;
                      Mutex.unlock mu;
                      let resp = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\n{}" in
                      ignore (try Unix.write_substring cfd resp 0 (String.length resp) with _ -> 0))
              | exception _ -> ())
          | exception _ -> ()
        done;
        try Unix.close fd with _ -> ())
      ()
  in
  (port, stop, mu, metrics_seen, traces_seen, th)

let test_peer_file_persistence () =
  let dir = mk_tmp "ufs-raft-peers" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
      Unix.mkdir (Filename.concat dir "raft") 0o755;
      let mk id host port : Raft_transport.peer = { id; host; port } in
      let cli_peers = [ mk 1L "127.0.0.1" 7521; mk 2L "127.0.0.1" 7522; mk 3L "127.0.0.1" 7523 ] in
      let dynamic_peers = [ mk 2L "127.0.0.1" 7522; mk 3L "127.0.0.1" 7523; mk 4L "10.0.0.4" 7524 ] in
      Raft_node_files.save_peers_file dir dynamic_peers;
      let cs : Raft_core.conf_state =
        { voters = [ 2L; 3L; 4L ]; learners = []; voters_outgoing = []; learners_next = []; auto_leave = false }
      in
      let merged = Raft_node_files.merge_startup_peers ~dir ~cli_peers ~conf_state:cs in
      check "dynamic peer 4 preserved across restart"
        (List.exists (fun (p : Raft_transport.peer) -> p.id = 4L && p.host = "10.0.0.4" && p.port = 7524) merged);
      check "removed peer 1 pruned across restart" (not (List.exists (fun (p : Raft_transport.peer) -> p.id = 1L) merged));
      check "merged peer count is 3" (List.length merged = 3))

let test_invalid_timers () =
  let dir = mk_tmp "ufs-raft-bad-timers" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
      let peers : Raft_transport.peer list = [ { id = 1L; host = "127.0.0.1"; port = 0 } ] in
      match
        Raft_node.start ~node_id:1L ~lineage:"bad-timer" ~stream:"s" ~dir ~host:"127.0.0.1"
          ~raft_port:0 ~peers ~tick_ms:50 ~election_ticks:2 ~heartbeat_ticks:2 ()
      with
      | Error _ -> ()
      | Ok n ->
          Raft_node.stop n;
          fail "expected invalid election_ticks <= heartbeat_ticks to fail")

let test_ready_otel_and_concurrent_waiters () =
  let dir = mk_tmp "ufs-raft-ops-node" in
  let otlp_port, stop_col, col_mu, metrics_seen, traces_seen, col_th = start_mock_otlp_collector () in
  Fun.protect
    ~finally:(fun () ->
      stop_col := true;
      (try Thread.join col_th with _ -> ());
      rm_rf dir)
    (fun () ->
      let peers : Raft_transport.peer list = [ { id = 1L; host = "127.0.0.1"; port = 0 } ] in
      let ep = Printf.sprintf "http://127.0.0.1:%d" otlp_port in
      match
        Raft_node.start ~node_id:1L ~lineage:"ops-test-v1" ~stream:"ops" ~dir ~host:"127.0.0.1"
          ~raft_port:0 ~peers ~fault_api_enabled:true ~tick_ms:25 ~election_ticks:6
          ~heartbeat_ticks:2 ~write_timeout_ms:2500 ~read_timeout_ms:1500
          ~otel_endpoint:ep ~otel_interval_ms:150 ()
      with
      | Error e -> fail ("start single-voter node failed: " ^ e)
      | Ok node ->
          Fun.protect ~finally:(fun () -> Raft_node.stop node) (fun () ->
              let deadline = Unix.gettimeofday () +. 5.0 in
              let rec wait_leader () =
                if (Raft_node.status node).role = Raft_core.Leader then ()
                else if Unix.gettimeofday () >= deadline then fail "single-voter leader timeout"
                else (Thread.delay 0.02; wait_leader ())
              in
              wait_leader ();
              let backend = Raft_node.backend node in
              let st = Raft_node.store node in
              let prom = Http_server.handle_request ~backend st (req "GET" "/metrics") in
              check "Prometheus /metrics removed (404)" (prom.status = 404);
              let trace_id = "0123456789abcdef0123456789abcdef" in
              let parent_id = "0123456789abcdef" in
              let tp = Printf.sprintf "00-%s-%s-01" trace_id parent_id in
              let r_ok = Http_server.handle_request ~backend st (req ~headers:[ ("traceparent", tp) ] "GET" "/ready") in
              check "/ready returns 200 when quorum is healthy" (r_ok.status = 200);
              check "/ready body says ready:true" (contains r_ok.body "\"ready\":true");
              let inp : Disk_store.append_input =
                { request_id = "dup-inflight-1"; commit_ts_ms = 1000L; valid_from_ms = 1000L;
                  valid_to_ms = None; entity_type = "item"; key = "same-req"; kind = Frame.Live;
                  schema = "uf.ops:test@1"; author = "test:ops"; basis = []; refs = []; payload = "hello-concurrent"; expected_rev = None; expected_lsn = None }
              in
              let results = Array.make 4 None in
              let threads = Array.init 4 (fun i -> Thread.create (fun () -> results.(i) <- Some (Raft_node.append node inp)) ()) in
              Array.iter Thread.join threads;
              let lsns = Array.to_list results |> List.map (function
                | Some (Disk_store.Committed r) -> r.lsn
                | Some (Disk_store.Unresolved { reason; _ }) -> fail ("concurrent identical request_id unresolved: " ^ reason)
                | Some (Disk_store.Rejected msg) -> fail ("concurrent identical request_id rejected: " ^ msg)
                | None -> fail "missing thread result") in
              check "all 4 concurrent callers received same committed LSN" (List.for_all (fun l -> l = List.hd lsns) lsns);
              let om = Http_server.handle_request ~backend st (req "GET" "/v1/otel/metrics") in
              check "/v1/otel/metrics returns 200" (om.status = 200);
              List.iter (fun tok -> check ("/v1/otel/metrics contains " ^ tok) (contains om.body tok))
                [ "\"resourceMetrics\""; "\"recollect.raft.term\""; "\"recollect.raft.proposals\"";
                  "\"recollect.raft.read_barriers\""; "\"recollect.store.committed_lsn\"" ];
              let ot = Http_server.handle_request ~backend st (req "GET" "/v1/otel/traces") in
              check "/v1/otel/traces returns 200" (ot.status = 200);
              check "/v1/otel/traces has resourceSpans" (contains ot.body "\"resourceSpans\"");
              check "/v1/otel/traces captured raft.append" (contains ot.body "\"raft.append\"");
              check "/v1/otel/traces captured raft.read_barrier" (contains ot.body "\"raft.read_barrier\"");
              check "/v1/otel/traces preserved W3C traceparent" (contains ot.body trace_id && contains ot.body parent_id);
              let push_deadline = Unix.gettimeofday () +. 3.0 in
              let rec wait_push () =
                Mutex.lock col_mu;
                let ok = !metrics_seen <> [] && !traces_seen <> [] in
                Mutex.unlock col_mu;
                if ok then ()
                else if Unix.gettimeofday () >= push_deadline then
                  fail "OTLP exporter did not push both /v1/metrics and /v1/traces"
                else (Thread.delay 0.05; wait_push ())
              in
              wait_push ();
              let paused = { Raft_transport.default_faults with paused = true } in
              check "set paused succeeds" (Result.is_ok (Raft_node.set_faults node paused));
              let r_paused = Http_server.handle_request ~backend st (req "GET" "/ready") in
              check "/ready returns 503 when paused" (r_paused.status = 503);
              check "/ready body says ready:false" (contains r_paused.body "\"ready\":false");
              ignore (Raft_node.set_faults node Raft_transport.default_faults)))

let test_otel_nesting_and_single_scope () =
  let open Http_json in
  let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None in
  let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None in
  let jlist k j = match jfield k j with Some (JArray xs) -> xs | _ -> [] in
  let tr = Otel.create_tracer ~resource_attrs:[ ("recollect.mode", `Str "raft") ] () in
  (* No incoming traceparent: with_request_headers must establish root traceId + parentSpanId
     so nested spans (raft.forward_append inside raft.append) share traceId and link via parentSpanId. *)
  let append_sid = Otel.new_span_id tr in
  Otel.with_request_headers [] (fun () ->
      let t0 = Otel.now_ns () in
      Otel.with_child_span tr ~span_id:append_sid (fun () ->
          Otel.record_span tr ~name:"raft.forward_append" ~kind:3 ~start_ns:t0 ~ok:true ~attrs:[] ());
      Otel.record_span tr ~span_id:append_sid ~name:"raft.append" ~kind:2 ~start_ns:t0 ~ok:true ~attrs:[] ());
  let spans =
    Otel.recent_traces_json tr |> jlist "resourceSpans" |> List.concat_map (jlist "scopeSpans")
    |> List.concat_map (jlist "spans")
  in
  let find_span name = List.find_opt (fun s -> jstr "name" s = Some name) spans in
  (match (find_span "raft.append", find_span "raft.forward_append") with
  | Some sp_app, Some sp_fwd ->
      let tid_app = Option.value (jstr "traceId" sp_app) ~default:"" in
      let tid_fwd = Option.value (jstr "traceId" sp_fwd) ~default:"" in
      let sid_app = Option.value (jstr "spanId" sp_app) ~default:"" in
      let pid_app = Option.value (jstr "parentSpanId" sp_app) ~default:"" in
      let pid_fwd = Option.value (jstr "parentSpanId" sp_fwd) ~default:"" in
      check "nested spans share non-empty 32-hex traceId without traceparent"
        (String.length tid_app = 32 && tid_app = tid_fwd);
      check "raft.forward_append links to raft.append via parentSpanId" (pid_fwd = sid_app && sid_app = append_sid);
      check "raft.append carries request root parentSpanId" (String.length pid_app = 16)
  | _ -> fail "expected both raft.append and raft.forward_append spans");
  (* Single-node OTel metrics and traces must use scope recollect.store *)
  let dir = mk_tmp "ufs-single-otel" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
      let st = Result.get_ok (Disk_store.open_store ~dir ~stream:"s" ()) in
      Fun.protect ~finally:(fun () -> Disk_store.close st) (fun () ->
          let rm = Http_server.handle_request st (req "GET" "/v1/otel/metrics") in
          check "single-node /v1/otel/metrics 200" (rm.status = 200);
          check "single-node metrics scope is recollect.store"
            (contains rm.body "\"recollect.store\"" && not (contains rm.body "\"recollect.raft\""));
          let rt = Http_server.handle_request st (req "GET" "/v1/otel/traces") in
          check "single-node /v1/otel/traces 200" (rt.status = 200);
          check "single-node traces scope is recollect.store"
            (contains rt.body "\"recollect.store\"" && not (contains rt.body "\"recollect.raft\""))))

let test_graceful_drain_3node () =
  let dir = mk_tmp "ufs-raft-drain" in
  let ports = free_ports 3 in
  let peers = List.mapi (fun i port -> { Raft_transport.id = Int64.of_int (i + 1); host = "127.0.0.1"; port }) ports in
  let started = ref [] in
  Fun.protect ~finally:(fun () -> List.iter Raft_node.stop !started; rm_rf dir) (fun () ->
      let nodes = Array.of_list (List.mapi (fun i port ->
        let ndir = Filename.concat dir (Printf.sprintf "n%d" (i + 1)) in
        Unix.mkdir ndir 0o755;
        match Raft_node.start ~node_id:(Int64.of_int (i + 1)) ~lineage:"drain-v1" ~stream:"ops" ~dir:ndir
          ~host:"127.0.0.1" ~raft_port:port ~peers ~tick_ms:25 ~election_ticks:6 ~heartbeat_ticks:2
          ~write_timeout_ms:2500 ~read_timeout_ms:1500 () with
        | Error e -> fail ("start drain node failed: " ^ e)
        | Ok n -> started := n :: !started; n) ports) in
      let find_leader () =
        let found = ref None in
        for i = 0 to 2 do if (Raft_node.status nodes.(i)).role = Raft_core.Leader then found := Some i done;
        !found
      in
      let deadline = Unix.gettimeofday () +. 6.0 in
      let rec wait_leader () =
        match find_leader () with
        | Some idx ->
            let r = Http_server.handle_request ~backend:(Raft_node.backend nodes.(idx)) (Raft_node.store nodes.(idx)) (req "GET" "/ready") in
            if r.status = 200 then idx
            else if Unix.gettimeofday () >= deadline then fail "3-node leader /ready timeout"
            else (Thread.delay 0.03; wait_leader ())
        | None when Unix.gettimeofday () >= deadline -> fail "3-node leader election timeout"
        | None -> Thread.delay 0.03; wait_leader ()
      in
      let lidx = wait_leader () in
      let lnode = nodes.(lidx) in
      let lb = Raft_node.backend lnode and ls = Raft_node.store lnode in
      check "GET /v1/raft/drain returns 405" ((Http_server.handle_request ~backend:lb ls (req "GET" "/v1/raft/drain")).status = 405);
      let dr = Http_server.handle_request ~backend:lb ls (req ~body:{|{"timeout_ms":3000}|} "POST" "/v1/raft/drain") in
      check "POST /v1/raft/drain returns 200" (dr.status = 200);
      check "drain body reports ok and draining" (contains dr.body "\"ok\":true" && contains dr.body "\"draining\":true");
      check "leader marked draining" (Raft_node.is_draining lnode);
      let rr = Http_server.handle_request ~backend:lb ls (req "GET" "/ready") in
      check "drained leader /ready returns 503" (rr.status = 503 && contains rr.body "\"ready\":false" && contains rr.body "draining");
      check "drained leader stepped down" ((Raft_node.status lnode).role <> Raft_core.Leader);
      let d2 = Unix.gettimeofday () +. 3.0 in
      let rec wait_new_leader () =
        match find_leader () with
        | Some j when j <> lidx ->
            let r = Http_server.handle_request ~backend:(Raft_node.backend nodes.(j)) (Raft_node.store nodes.(j)) (req "GET" "/ready") in
            if r.status = 200 then ()
            else if Unix.gettimeofday () >= d2 then fail "new leader /ready timeout"
            else (Thread.delay 0.03; wait_new_leader ())
        | _ when Unix.gettimeofday () >= d2 -> fail "leadership did not transfer to another voter"
        | _ -> Thread.delay 0.03; wait_new_leader ()
      in
      wait_new_leader ())

let () =
  Random.self_init ();
  test_peer_file_persistence ();
  test_invalid_timers ();
  test_ready_otel_and_concurrent_waiters ();
  test_otel_nesting_and_single_scope ();
  test_graceful_drain_3node ();
  Printf.printf "PASS: Raft operational hardening, /ready, OTel OTLP metrics/traces, peer persistence, waiters & graceful drain\n%!"
