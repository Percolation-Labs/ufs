(* End-to-end 3-node Raft integration test for the Kafka-style supply-chain
   firehose and playable temporal graph construction benchmark. *)

open Graph_bench_lib

let mk_tmp prefix =
  let p = Filename.temp_file prefix "" in
  Unix.unlink p;
  Unix.mkdir p 0o755;
  p

let rec rm_rf path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Unix.setsockopt fd Unix.SO_REUSEADDR true;
      Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> failwith "no port")

let find_recollectd () =
  List.find Sys.file_exists
    [ "../../bin/recollectd.exe"; "_build/default/bin/recollectd.exe"; "./bin/recollectd.exe" ]

let wait_ready endpoints =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec loop () =
    let ok =
      Array.for_all
        (fun ep ->
          match Bench_http.request ~timeout:1.5 ~ep ~meth:"GET" ~path:"/ready" () with
          | Ok (200, _) -> true
          | _ -> false)
        endpoints
    in
    if ok then ()
    else if Unix.gettimeofday () >= deadline then failwith "3-node Raft cluster /ready timeout"
    else (Unix.sleepf 0.1; loop ())
  in
  loop ()

let () =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let dir = mk_tmp "recollect_graph_bench" and exe = find_recollectd () in
  let hp = Array.init 3 (fun _ -> free_port ()) and rp = Array.init 3 (fun _ -> free_port ()) in
  let peers =
    String.concat "," (List.init 3 (fun i -> Printf.sprintf "%d@127.0.0.1:%d" (i + 1) rp.(i)))
  in
  let pids = Array.make 3 0 in
  let cleanup () =
    Array.iter (fun pid -> if pid > 0 then try Unix.kill pid Sys.sigkill with _ -> ()) pids;
    Unix.sleepf 0.15;
    rm_rf dir
  in
  Fun.protect ~finally:cleanup (fun () ->
    let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
    Fun.protect ~finally:(fun () -> Unix.close dn) (fun () ->
      for i = 0 to 2 do
        let ndir = Filename.concat dir (Printf.sprintf "n%d" (i + 1)) in
        Unix.mkdir ndir 0o755;
        let args =
          [|
            exe; "--host"; "127.0.0.1"; "--port"; string_of_int hp.(i); "--dir"; ndir;
            "--stream"; "supply_chain"; "--raft-id"; string_of_int (i + 1);
            "--raft-port"; string_of_int rp.(i); "--raft-lineage"; "graph-bench-test";
            "--raft-peers"; peers;
          |]
        in
        pids.(i) <- Unix.create_process exe args dn dn dn
      done);
    let endpoints =
      Array.init 3 (fun i -> Bench_http.parse_endpoint (Printf.sprintf "http://127.0.0.1:%d" hp.(i)))
    in
    wait_ready endpoints;
    let lm = Supply_chain.run_scenario_story ~endpoints () in
    let ingest =
      Supply_chain.run_firehose ~endpoints ~events:600 ~batch_size:30 ~workers:4 ~dup_pct:10
        ~retro_pct:15 ~seed:7 ()
    in
    assert (ingest.committed = ingest.total_events_sent);
    assert (ingest.deduplicated > 0);
    let frames = Graph_player.verify_story_playback ~endpoints lm in
    assert (List.length frames = 4);
    let replay = Graph_player.play_log_forward ~endpoints () in
    assert (replay.frames_replayed >= 610);
    assert (replay.live_entities > 20);
    assert (replay.graph_edges > 20);
    let parity = Graph_player.verify_parity ~endpoints () in
    assert (parity.nodes_checked = 3 && parity.all_match);
    Printf.printf
      "PASS: 3-node Raft graph_bench (ingest=%.0f ev/s, dedup=%d, replay=%d frames @ %.0f/s, 3/3 parity=%s)\n%!"
      ingest.events_per_sec ingest.deduplicated replay.frames_replayed replay.frames_per_sec
      (String.sub parity.blake2b_256 0 12))
