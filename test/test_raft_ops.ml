(* Operational Raft verification: /ready, /metrics, persistent peer endpoints,
   concurrent identical-request_id waiters, and configurable Raft timers. *)

open Recollect

let fail msg =
  Printf.eprintf "FAIL: %s\n%!" msg;
  exit 1

let check msg cond = if not cond then fail msg

let mk_tmp prefix =
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s-%d-%06x" prefix (Unix.getpid ()) (Random.int 0xffffff))
  in
  Unix.mkdir base 0o755;
  base

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let contains hay needle =
  let hl = String.length hay and nl = String.length needle in
  if nl = 0 then true
  else if nl > hl then false
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub hay i nl = needle then true
      else loop (i + 1)
    in
    loop 0

let req meth path =
  { Http_server.meth; path; query = []; headers = []; body = "" }

let test_peer_file_persistence () =
  let dir = mk_tmp "ufs-raft-peers" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
      Unix.mkdir (Filename.concat dir "raft") 0o755;
      let cli_peers : Raft_transport.peer list =
        [
          { id = 1L; host = "127.0.0.1"; port = 7521 };
          { id = 2L; host = "127.0.0.1"; port = 7522 };
          { id = 3L; host = "127.0.0.1"; port = 7523 };
        ]
      in
      let dynamic_peers : Raft_transport.peer list =
        [
          { id = 2L; host = "127.0.0.1"; port = 7522 };
          { id = 3L; host = "127.0.0.1"; port = 7523 };
          { id = 4L; host = "10.0.0.4"; port = 7524 };
        ]
      in
      Raft_node_files.save_peers_file dir dynamic_peers;
      let cs : Raft_core.conf_state =
        { voters = [ 2L; 3L; 4L ]; learners = []; voters_outgoing = []; learners_next = []; auto_leave = false }
      in
      let merged = Raft_node_files.merge_startup_peers ~dir ~cli_peers ~conf_state:cs in
      check "dynamic peer 4 preserved across restart"
        (List.exists (fun (p : Raft_transport.peer) -> p.id = 4L && p.host = "10.0.0.4" && p.port = 7524) merged);
      check "removed peer 1 pruned across restart"
        (not (List.exists (fun (p : Raft_transport.peer) -> p.id = 1L) merged));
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

let test_ready_metrics_and_concurrent_waiters () =
  let dir = mk_tmp "ufs-raft-ops-node" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
      let peers : Raft_transport.peer list = [ { id = 1L; host = "127.0.0.1"; port = 0 } ] in
      match
        Raft_node.start ~node_id:1L ~lineage:"ops-test-v1" ~stream:"ops" ~dir ~host:"127.0.0.1"
          ~raft_port:0 ~peers ~fault_api_enabled:true ~tick_ms:25 ~election_ticks:6
          ~heartbeat_ticks:2 ~write_timeout_ms:2500 ~read_timeout_ms:1500 ()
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
              let r_ok = Http_server.handle_request ~backend st (req "GET" "/ready") in
              check "/ready returns 200 when quorum is healthy" (r_ok.status = 200);
              check "/ready body says ready:true" (contains r_ok.body "\"ready\":true");
              let inp : Disk_store.append_input =
                {
                  request_id = "dup-inflight-1";
                  commit_ts_ms = 1000L;
                  valid_from_ms = 1000L;
                  valid_to_ms = None;
                  entity_type = "item";
                  key = "same-req";
                  kind = Frame.Live;
                  schema = "uf.ops:test@1";
                  author = "test:ops";
                  basis = [];
                  refs = [];
                  payload = "hello-concurrent";
                }
              in
              let results = Array.make 4 None in
              let threads =
                Array.init 4 (fun i ->
                    Thread.create (fun () -> results.(i) <- Some (Raft_node.append node inp)) ())
              in
              Array.iter Thread.join threads;
              let lsns =
                Array.to_list results
                |> List.map (function
                     | Some (Disk_store.Committed r) -> r.lsn
                     | Some (Disk_store.Unresolved { reason; _ }) ->
                         fail ("concurrent identical request_id unresolved: " ^ reason)
                     | Some (Disk_store.Rejected msg) ->
                         fail ("concurrent identical request_id rejected: " ^ msg)
                     | None -> fail "missing thread result")
              in
              let first_lsn = List.hd lsns in
              check "all 4 concurrent callers received same committed LSN"
                (List.for_all (fun l -> l = first_lsn) lsns);
              let m = Http_server.handle_request ~backend st (req "GET" "/metrics") in
              check "/metrics returns 200" (m.status = 200);
              List.iter
                (fun metric -> check ("/metrics contains " ^ metric) (contains m.body metric))
                [
                  "recollect_raft_role{node_id=\"1\",role=\"leader\"} 1";
                  "recollect_raft_term{node_id=\"1\"}";
                  "recollect_raft_proposals_total{node_id=\"1\",outcome=\"ok\"}";
                  "recollect_raft_read_barriers_total{node_id=\"1\",outcome=\"ok\"}";
                  "recollect_raft_leader_changes_total{node_id=\"1\"}";
                  "recollect_store_committed_lsn{node_id=\"1\"} 1";
                ];
              let paused = { Raft_transport.default_faults with paused = true } in
              check "set paused succeeds" (Result.is_ok (Raft_node.set_faults node paused));
              let r_paused = Http_server.handle_request ~backend st (req "GET" "/ready") in
              check "/ready returns 503 when paused" (r_paused.status = 503);
              check "/ready body says ready:false" (contains r_paused.body "\"ready\":false");
              ignore (Raft_node.set_faults node Raft_transport.default_faults)))

let () =
  Random.self_init ();
  test_peer_file_persistence ();
  test_invalid_timers ();
  test_ready_metrics_and_concurrent_waiters ();
  Printf.printf "PASS: Raft operational hardening, /ready, /metrics, peer persistence & waiters\n%!"
