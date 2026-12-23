(* Adversarial break-test suite targeting real distributed & crash-window bugs:
   1. Crash between Disk_store snapshot swap and Raft_wal persist (applied > WAL commit)
   2. Isolated stale-leader linearizability & split-brain write rejection
   3. Aggressive multi-segment snapshot recovery (>10 segments) across simultaneous kills
   4. Dynamic 5+1 membership replacement surviving a FULL cluster restart with old CLI flags
   5. Connection-cap 503 backpressure + Slowloris header-dribble timeout *)

open Recollect
open Http_json

let fail msg = failwith ("BROKEN: " ^ msg)
let check msg cond = if not cond then fail msg

let mk_tmp prefix =
  let p = Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "%s-%d-%06x" prefix (Unix.getpid ()) (Random.int 0xffffff)) in
  Unix.mkdir p 0o755; p

let rec rm_rf p =
  if Sys.file_exists p then
    if Sys.is_directory p then (Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p); Unix.rmdir p)
    else Unix.unlink p

let free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> fail "no port")

let http_req ?(timeout = 4.0) ~port ~meth ~path ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let req = Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      meth path port (String.length body) body in
    let rec send off = if off < String.length req then let n = Unix.write_substring fd req off (String.length req - off) in send (off + n) in
    send 0;
    let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
    let rec recv () = match Unix.read fd tmp 0 4096 with 0 -> () | n -> Buffer.add_subbytes buf tmp 0 n; recv () in
    recv ();
    let raw = Buffer.contents buf in
    let rec find i = if i + 3 >= String.length raw then fail "bad http" else if String.sub raw i 4 = "\r\n\r\n" then i else find (i + 1) in
    let sep = find 0 in
    let line = List.hd (String.split_on_char '\r' (String.sub raw 0 sep)) in
    (int_of_string (List.nth (String.split_on_char ' ' line) 1), String.sub raw (sep + 4) (String.length raw - sep - 4)))

let jparse s = match Json_parser.parse s with Ok j -> j | Error e -> fail ("bad json: " ^ e)
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None

let append_body ~rid ~key ~payload =
  json_to_string (JObject [
    ("request_id", JString rid); ("schema", JString "uf.break:v1@1"); ("author", JString "redteam:v1");
    ("entity_type", JString "kv"); ("key", JString key); ("valid_from_ms", JInt 1000L); ("payload", JString payload) ])

let find_recollectd () =
  List.find Sys.file_exists [ "../bin/recollectd.exe"; "_build/default/bin/recollectd.exe"; "./bin/recollectd.exe" ]

let spawn_node ~exe ~dir ~id ~hport ~rport ~peers ~lineage ?(compact = 16) ?(max_seg = 4096) ?(max_conns = 64) () =
  let ndir = Filename.concat dir (Printf.sprintf "n%d" id) in
  if not (Sys.file_exists ndir) then Unix.mkdir ndir 0o755;
  let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
  let log = Unix.openfile (Filename.concat dir (Printf.sprintf "n%d.log" id)) [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644 in
  let args = [| exe; "--host"; "127.0.0.1"; "--port"; string_of_int hport; "--dir"; ndir;
                "--stream"; "break"; "--max-segment-bytes"; string_of_int max_seg;
                "--max-connections"; string_of_int max_conns;
                "--raft-id"; string_of_int id; "--raft-port"; string_of_int rport;
                "--raft-lineage"; lineage; "--raft-peers"; peers;
                "--raft-compact-after"; string_of_int compact; "--raft-fault-api" |] in
  let pid = Unix.create_process exe args dn log log in Unix.close dn; Unix.close log; pid

let dump_logs dir =
  for id = 1 to 6 do
    let p = Filename.concat dir (Printf.sprintf "n%d.log" id) in
    if Sys.file_exists p then
      let s = In_channel.with_open_bin p In_channel.input_all in
      if String.trim s <> "" then Printf.eprintf "--- n%d.log ---\n%s\n%!" id s
  done

let wait_ready ports =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec loop () =
    let ok = List.for_all (fun p -> try fst (http_req ~timeout:1.5 ~port:p ~meth:"GET" ~path:"/ready" ()) = 200 with _ -> false) ports in
    if ok then () else if Unix.gettimeofday () >= deadline then fail "cluster /ready timeout"
    else (Unix.sleepf 0.1; loop ())
  in loop ()

let find_leader ports =
  let rec loop = function
    | [] -> None
    | (id, p) :: rest -> (
        match (try Some (http_req ~timeout:1.5 ~port:p ~meth:"GET" ~path:"/v1/raft/status" ()) with _ -> None) with
        | Some (200, b) when jstr "role" (jparse b) = Some "leader" -> Some (id, p)
        | _ -> loop rest)
  in loop ports

let wait_parity ports =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec loop () =
    let ds = List.map (fun p -> try let c, b = http_req ~timeout:2.0 ~port:p ~meth:"GET" ~path:"/v1/verify" () in
      if c = 200 then jstr "blake2b_256" (jparse b) else None with _ -> None) ports in
    match ds with
    | Some d :: _ when List.for_all (fun x -> x = Some d) ds -> d
    | _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.15; loop ()
    | _ -> fail "cluster BLAKE2B-256 parity timeout"
  in loop ()

(* BREAK #1: Crash right after Disk_store applied_raft_index advances past WAL commit *)
let test_break_1_store_ahead_of_wal_crash () =
  let dir = mk_tmp "ufs-break1" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let peers : Raft_transport.peer list = [ { id = 1L; host = "127.0.0.1"; port = 0 } ] in
    let st = Result.get_ok (Disk_store.open_store ~dir ~stream:"s" ~lineage:"break1" ()) in
    let inp : Disk_store.append_input = {
      request_id = "r1"; commit_ts_ms = 1L; valid_from_ms = 1L; valid_to_ms = None;
      entity_type = "k"; key = "k1"; kind = Frame.Live; schema = "s@1"; author = "a";
      basis = []; refs = []; payload = "v1"; expected_rev = None; expected_lsn = None } in
    ignore (Disk_store.apply_raft_batch st ~raft_index:50L ~raft_term:3L [ inp ]);
    Disk_store.close st;
    (* WAL is still at commit=0 (simulating crash between install_snapshot and Raft_wal.persist) *)
    let wal = Result.get_ok (Raft_wal.open_wal ~dir:(Filename.concat dir "raft") ~initial_voters:[ 1L ] ()) in
    Raft_wal.close wal;
    match Raft_node.start ~node_id:1L ~lineage:"break1" ~stream:"s" ~dir ~host:"127.0.0.1" ~raft_port:0 ~peers () with
    | Error e -> fail ("BREAK #1 HIT! Node cannot boot when Disk_store.applied > Raft_wal.commit: " ^ e)
    | Ok node ->
        Raft_node.stop node;
        Printf.printf "  [PASS] Break #1: Node recovers cleanly when Disk_store.applied > Raft_wal.commit\n%!")

(* BREAK #2 + #3 + #4: Stale leader linearizability, 15+ segment snapshot storm, and 5+1 full restart *)
let test_break_2_3_4_distributed_torture () =
  let dir = mk_tmp "ufs-break-dist" and exe = find_recollectd () in
  let hp = Array.init 6 (fun _ -> free_port ()) and rp = Array.init 6 (fun _ -> free_port ()) in
  let peers5 = String.concat "," (List.init 5 (fun i -> Printf.sprintf "%d@127.0.0.1:%d" (i + 1) rp.(i))) in
  let peers6 = Printf.sprintf "%s,6@127.0.0.1:%d" peers5 rp.(5) in
  let pids = Array.make 6 0 in
  let kill i = if pids.(i) > 0 then (try Unix.kill pids.(i) Sys.sigkill with _ -> ()); pids.(i) <- 0 in
  let start i pspec = pids.(i) <- spawn_node ~exe ~dir ~id:(i + 1) ~hport:hp.(i) ~rport:rp.(i) ~peers:pspec ~lineage:"break-dist" ~compact:4 ~max_seg:320 () in
  Fun.protect ~finally:(fun () -> for i = 0 to 5 do kill i done; Unix.sleepf 0.15; rm_rf dir) (fun () ->
    try
    for i = 0 to 4 do start i peers5 done;
    let ports5 = List.init 5 (fun i -> hp.(i)) in
    let id_ports5 = List.init 5 (fun i -> (i + 1, hp.(i))) in
    wait_ready ports5;
    let lid, lp = Option.get (find_leader id_ports5) in
    (* Write v1 for key "hot" *)
    check "write v1" (fst (http_req ~port:lp ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~rid:"b2-v1" ~key:"hot" ~payload:"v1") ()) = 200);
    (* BREAK #2: Isolate leader lid from all other 4 nodes *)
    let others = List.filter (fun (id, _) -> id <> lid) id_ports5 in
    let blk ids = json_to_string (JObject [ ("blocked_peers", JArray (List.map (fun x -> JInt (Int64.of_int x)) ids)) ]) in
    ignore (http_req ~port:lp ~meth:"POST" ~path:"/v1/raft/faults" ~body:(blk (List.map fst others)) ());
    List.iter (fun (_, p) -> ignore (http_req ~port:p ~meth:"POST" ~path:"/v1/raft/faults" ~body:(blk [ lid ]) ())) others;
    (* Wait for majority (4 nodes) to elect a new leader and commit v2 *)
    let rec write_v2 tries =
      let _, p = List.hd others in
      match (try fst (http_req ~timeout:2.0 ~port:p ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~rid:"b2-v2" ~key:"hot" ~payload:"v2") ()) with _ -> 503) with
      | 200 -> ()
      | 503 when tries > 0 -> Unix.sleepf 0.15; write_v2 (tries - 1)
      | c -> fail (Printf.sprintf "majority write v2 failed HTTP %d" c)
    in
    write_v2 30;
    (* Hammer isolated stale leader lid: MUST return 503, NEVER stale v1 or 200 write! *)
    let rc, rb = http_req ~timeout:3.5 ~port:lp ~meth:"GET" ~path:"/v1/entity?type=kv&key=hot" () in
    check (Printf.sprintf "BREAK #2 HIT! Stale leader served HTTP %d (%s)" rc rb) (rc = 503);
    let wc, _ = http_req ~timeout:4.5 ~port:lp ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~rid:"b2-split" ~key:"hot" ~payload:"split") () in
    check (Printf.sprintf "BREAK #2 HIT! Stale leader accepted write HTTP %d" wc) (wc = 503);
    List.iter (fun p -> ignore (http_req ~port:p ~meth:"POST" ~path:"/v1/raft/faults" ~body:{|{"reset":true}|} ())) ports5;
    wait_ready ports5;
    let hc, hb = http_req ~port:lp ~meth:"GET" ~path:"/v1/entity?type=kv&key=hot" () in
    check "healed former leader reads v2" (hc = 200 && jstr "payload" (jparse hb) = Some "v2");
    Printf.printf "  [PASS] Break #2: Isolated stale leader rejected split-brain write & stale read (503 -> v2)\n%!";

    (* BREAK #3: Kill 2 followers, pump 45 writes across many 320B segments + compact=4, then kill leader & revive both stale followers *)
    let lid2, _ = Option.get (find_leader id_ports5) in
    let flws = List.filter (fun (id, _) -> id <> lid2) id_ports5 in
    let dead_a = fst (List.nth flws 0) - 1 and dead_b = fst (List.nth flws 1) - 1 in
    let alive_p = snd (List.nth flws 2) in
    kill dead_a; kill dead_b;
    for k = 1 to 45 do
      let rec go tries =
        let c, _ = http_req ~port:alive_p ~meth:"POST" ~path:"/v1/append"
          ~body:(append_body ~rid:(Printf.sprintf "b3-%d" k) ~key:(Printf.sprintf "k-%d" k) ~payload:(String.make 60 'x')) () in
        if c = 200 then () else if c = 503 && tries > 0 then (Unix.sleepf 0.1; go (tries - 1)) else fail ("b3 write HTTP " ^ string_of_int c)
      in go 20
    done;
    (* Kill current leader AND revive both heavily lagged followers simultaneously *)
    kill (lid2 - 1);
    start dead_a peers5; start dead_b peers5; start (lid2 - 1) peers5;
    wait_ready ports5;
    ignore (wait_parity ports5);
    Printf.printf "  [PASS] Break #3: Dual stale followers recovered multi-segment snapshot across leader SIGKILL (5/5 parity)\n%!";

    (* BREAK #4: Add node 6, promote, kill+remove node 1, then STOP ALL 5 and restart 2..5 with OLD static peers5 flag! *)
    start 5 peers6;
    let rec cc action id host rport tries =
      let _, lport = Option.get (find_leader id_ports5) in
      let body = json_to_string (JObject ([ ("action", JString action); ("node_id", JInt (Int64.of_int id)) ]
        @ (match (host, rport) with Some h, Some p -> [ ("host", JString h); ("raft_port", JInt (Int64.of_int p)) ] | _ -> []))) in
      let c, b = http_req ~port:lport ~meth:"POST" ~path:"/v1/raft/conf-change" ~body () in
      if c = 200 then () else if (c = 503 || c = 409) && tries > 0 then (Unix.sleepf 0.2; cc action id host rport (tries - 1))
      else fail (Printf.sprintf "conf-change %s failed HTTP %d: %s" action c b)
    in
    cc "add_learner" 6 (Some "127.0.0.1") (Some rp.(5)) 20;
    Unix.sleepf 0.6;
    cc "add_voter" 6 (Some "127.0.0.1") (Some rp.(5)) 20;
    kill 0;
    let id_ports_26 = [ (2, hp.(1)); (3, hp.(2)); (4, hp.(3)); (5, hp.(4)); (6, hp.(5)) ] in
    let rec rem tries =
      match find_leader id_ports_26 with
      | Some (_, lport) ->
          let c, _ = http_req ~port:lport ~meth:"POST" ~path:"/v1/raft/conf-change" ~body:{|{"action":"remove_node","node_id":1}|} () in
          if c = 200 then () else if tries > 0 then (Unix.sleepf 0.2; rem (tries - 1)) else fail "remove_node 1 failed"
      | None when tries > 0 -> Unix.sleepf 0.2; rem (tries - 1)
      | None -> fail "no leader after kill 1"
    in rem 30;
    (* Now stop ALL surviving nodes 2..6 and restart 2..5 with ORIGINAL peers5 (no node 6 in CLI flag!) *)
    for i = 1 to 5 do kill i done;
    Unix.sleepf 0.3;
    for i = 1 to 4 do start i peers5 done;
    start 5 peers6;
    let ports_26 = [ hp.(1); hp.(2); hp.(3); hp.(4); hp.(5) ] in
    wait_ready ports_26;
    let c_post, _ = http_req ~port:hp.(5) ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~rid:"b4-after-restart" ~key:"post" ~payload:"survived") () in
    check "BREAK #4 HIT! Node 6 failed to commit after full cluster restart with old static --raft-peers" (c_post = 200);
    ignore (wait_parity ports_26);
    Printf.printf "  [PASS] Break #4: Dynamic 5+1 replacement survived FULL cluster restart via persisted peers.rcl\n%!"
    with exn -> dump_logs dir; raise exn)

(* BREAK #5: Connection cap 503 backpressure + Slowloris header-dribble DoS check *)
let test_break_5_conn_cap_and_slowloris () =
  let dir = mk_tmp "ufs-break5" and exe = find_recollectd () in
  let hp = free_port () and rp = free_port () in
  let peers = Printf.sprintf "1@127.0.0.1:%d" rp in
  let pid = spawn_node ~exe ~dir ~id:1 ~hport:hp ~rport:rp ~peers ~lineage:"break5" ~max_conns:2 () in
  Fun.protect ~finally:(fun () -> (try Unix.kill pid Sys.sigkill with _ -> ()); Unix.sleepf 0.1; rm_rf dir) (fun () ->
    wait_ready [ hp ];
    (* Open 2 stalling Slowloris sockets dribbling 1 byte every 0.4s *)
    let open_slow () =
      let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.setsockopt_float fd Unix.SO_RCVTIMEO 1.0;
      Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, hp));
      ignore (Unix.write_substring fd "GET /health HTTP/1.1\r\nX-Slow: " 0 30);
      fd
    in
    let s1 = open_slow () and s2 = open_slow () in
    Fun.protect ~finally:(fun () -> (try Unix.close s1 with _ -> ()); try Unix.close s2 with _ -> ()) (fun () ->
      Unix.sleepf 0.15;
      (* 3rd connection MUST get immediate 503 backpressure! *)
      let c3, _ = http_req ~timeout:2.0 ~port:hp ~meth:"GET" ~path:"/health" () in
      check (Printf.sprintf "expected immediate 503 at max-connections=2, got %d" c3) (c3 = 503);
      (* Keep dribbling bytes on s1 & s2 for 6s: server MUST evict Slowloris sockets via total header deadline! *)
      for _ = 1 to 14 do
        (try ignore (Unix.write_substring s1 "a" 0 1) with _ -> ());
        (try ignore (Unix.write_substring s2 "a" 0 1) with _ -> ());
        Unix.sleepf 0.45
      done;
      let s1_buf = Bytes.create 256 in
      let n1 = try Unix.read s1 s1_buf 0 256 with _ -> 0 in
      let s1_resp = Bytes.sub_string s1_buf 0 n1 in
      check ("expected Slowloris socket to receive 408 Request Timeout, got: " ^ s1_resp)
        (String.length s1_resp >= 12 && String.sub s1_resp 0 12 = "HTTP/1.1 408");
      let c_after, _ = http_req ~timeout:2.0 ~port:hp ~meth:"GET" ~path:"/health" () in
      check (Printf.sprintf "BREAK #5 HIT! Slowloris held connection slots indefinitely (got HTTP %d)" c_after) (c_after = 200);
      Printf.printf "  [PASS] Break #5: max-connections=2 returned immediate 503 and evicted Slowloris dribblers with 408\n%!"))

let () =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Printf.printf "=== Recollect Raft Adversarial Break-Test Suite ===\n%!";
  test_break_1_store_ahead_of_wal_crash ();
  test_break_2_3_4_distributed_torture ();
  test_break_5_conn_cap_and_slowloris ();
  Printf.printf "ALL BREAK TESTS PASSED.\n%!"
