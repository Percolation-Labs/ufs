(* Five-node real-process recollectd Raft fault-proof acceptance suite
   (UFS-RAFT-1 .. UFS-RAFT-4). *)

open Recollect

let assert_true msg c = if not c then failwith ("ASSERT FAILED: " ^ msg)

let reserve_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let port = match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> failwith "port" in
  Unix.close fd;
  port

let make_temp_dir prefix =
  let dir = Printf.sprintf "%s/%s-%d-%d" (Filename.get_temp_dir_name ()) prefix (Unix.getpid ()) (Random.int 1_000_000) in
  Unix.mkdir dir 0o755;
  dir

let http_req ~port ~meth ~path ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt_float fd Unix.SO_RCVTIMEO 6.0;
      Unix.setsockopt_float fd Unix.SO_SNDTIMEO 4.0;
      Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      let req =
        Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
          meth path port (String.length body) body
      in
      let rec send off =
        if off < String.length req then
          let n = Unix.write_substring fd req off (String.length req - off) in
          send (off + n)
      in
      send 0;
      let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
      let rec recv () =
        match Unix.read fd tmp 0 4096 with
        | 0 -> ()
        | n -> Buffer.add_subbytes buf tmp 0 n; recv ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv ()
      in
      recv ();
      let raw = Buffer.contents buf in
      let sep =
        let rec find i =
          if i + 3 >= String.length raw then None
          else if String.sub raw i 4 = "\r\n\r\n" then Some i
          else find (i + 1)
        in
        find 0
      in
      match sep with
      | None -> (0, raw)
      | Some idx ->
          let hdr = String.sub raw 0 idx in
          let body = String.sub raw (idx + 4) (String.length raw - idx - 4) in
          let line = List.hd (String.split_on_char '\r' hdr) in
          let status =
            match String.split_on_char ' ' line with
            | _ :: code :: _ -> int_of_string code
            | _ -> 0
          in
          (status, body))

let json_field body key =
  match Http_json.Json_parser.parse body with
  | Ok (Http_json.JObject fields) -> List.assoc_opt key fields
  | _ -> None

let append_body ?(req_id = "r1") ?(payload = "v1") key =
  Printf.sprintf
    {|{"request_id":"%s","schema":"uf.topic:orders@1","author":"uf:test","entity_type":"order","key":"%s","valid_from_ms":1000,"payload":"%s"}|}
    req_id key payload

type proc = {
  id : int;
  http_port : int;
  raft_port : int;
  dir : string;
  mutable pid : int option;
}

let recollectd_bin = "../bin/recollectd.exe"

let spawn_node ~lineage ~peers_arg p =
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
  let argv =
    [|
      recollectd_bin;
      "--host"; "127.0.0.1";
      "--port"; string_of_int p.http_port;
      "--dir"; p.dir;
      "--stream"; "orders";
      "--max-segment-bytes"; "512";
      "--raft-id"; string_of_int p.id;
      "--raft-port"; string_of_int p.raft_port;
      "--raft-lineage"; lineage;
      "--raft-peers"; peers_arg;
      "--raft-compact-after"; "8";
    |]
  in
  let pid = Unix.create_process recollectd_bin argv devnull devnull devnull in
  Unix.close devnull;
  p.pid <- Some pid

let kill_node p =
  match p.pid with
  | None -> ()
  | Some pid ->
      (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
      (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ());
      p.pid <- None

let wait_health p =
  let deadline = Unix.gettimeofday () +. 8.0 in
  let rec loop () =
    match http_req ~port:p.http_port ~meth:"GET" ~path:"/health" () with
    | 200, _ -> ()
    | _ ->
        if Unix.gettimeofday () >= deadline then failwith ("health timeout node " ^ string_of_int p.id);
        Unix.sleepf 0.05;
        loop ()
    | exception _ ->
        if Unix.gettimeofday () >= deadline then failwith ("connect timeout node " ^ string_of_int p.id);
        Unix.sleepf 0.05;
        loop ()
  in
  loop ()

let post_with_retry ~port ~path ~body =
  let deadline = Unix.gettimeofday () +. 10.0 in
  let rec loop () =
    let st, resp = http_req ~port ~meth:"POST" ~path ~body () in
    if st = 200 then resp
    else if st = 503 && Unix.gettimeofday () < deadline then (Unix.sleepf 0.1; loop ())
    else failwith (Printf.sprintf "POST %s on port %d failed HTTP %d: %s" path port st resp)
  in
  loop ()

let verify_digest p =
  let deadline = Unix.gettimeofday () +. 10.0 in
  let rec loop () =
    let st, resp = http_req ~port:p.http_port ~meth:"GET" ~path:"/v1/verify" () in
    if st = 200 then
      match (json_field resp "records", json_field resp "last_lsn", json_field resp "blake2b_256") with
      | Some (Http_json.JInt recs), Some (Http_json.JInt lsn), Some (Http_json.JString dig) -> (recs, lsn, dig)
      | _ -> failwith ("bad verify json: " ^ resp)
    else if st = 503 && Unix.gettimeofday () < deadline then (Unix.sleepf 0.1; loop ())
    else failwith (Printf.sprintf "GET /v1/verify failed HTTP %d: %s" st resp)
  in
  loop ()

let run_suite () =
  Printf.printf "=== Five-Node Real-Process Raft Fault-Proof Suite ===\n%!";
  let root = make_temp_dir "ufs-raft5" in
  let lineage = "ufs-raft5-shared-lineage-01" in
  let nodes =
    Array.init 5 (fun i ->
        let id = i + 1 in
        let dir = Filename.concat root (Printf.sprintf "node-%d" id) in
        Unix.mkdir dir 0o755;
        { id; http_port = reserve_port (); raft_port = reserve_port (); dir; pid = None })
  in
  let peers_arg =
    Array.to_list nodes
    |> List.map (fun p -> Printf.sprintf "%d@127.0.0.1:%d" p.id p.raft_port)
    |> String.concat ","
  in
  Fun.protect
    ~finally:(fun () -> Array.iter kill_node nodes)
    (fun () ->
      Array.iter (spawn_node ~lineage ~peers_arg) nodes;
      Array.iter wait_health nodes;
      (* 1. Write to every node (exercising leader + transparent follower forwarding). *)
      Array.iter
        (fun p ->
          let req = Printf.sprintf "init-%d" p.id in
          let resp = post_with_retry ~port:p.http_port ~path:"/v1/append" ~body:(append_body ~req_id:req (Printf.sprintf "k-%d" p.id)) in
          assert_true "shared cluster lineage in receipt"
            (json_field resp "lineage" = Some (Http_json.JString lineage)))
        nodes;
      (* 2. Missing request_id rejected with 400 in Raft mode. *)
      let st_no_req, _ =
        http_req ~port:nodes.(0).http_port ~meth:"POST" ~path:"/v1/append"
          ~body:{|{"schema":"uf.topic:orders@1","author":"uf:test","entity_type":"order","key":"bad","payload":"x"}|} ()
      in
      assert_true "missing request_id returns 400" (st_no_req = 400);
      (* 3. Cross-node retry deduplication & payload conflict. *)
      let dedup = post_with_retry ~port:nodes.(2).http_port ~path:"/v1/append" ~body:(append_body ~req_id:"init-1" "k-1") in
      assert_true "cross-node retry deduplicated" (json_field dedup "deduplicated" = Some (Http_json.JBool true));
      let st_conf, _ =
        http_req ~port:nodes.(3).http_port ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~req_id:"init-1" ~payload:"DIFF" "k-1") ()
      in
      assert_true "payload conflict returns 409" (st_conf = 409);
      Printf.printf "  [PASS] 5-node election, follower forwarding, required request_id, dedup & conflict\n%!";
      (* 4. Kill node 5, roll segments & trigger WAL compaction across nodes 1-4, then kill node 4 (3/5 quorum). *)
      kill_node nodes.(4);
      let big = String.make 140 'x' in
      for i = 1 to 10 do
        ignore
          (post_with_retry ~port:nodes.(0).http_port ~path:"/v1/append"
             ~body:(append_body ~req_id:(Printf.sprintf "comp-%d" i) ~payload:big (Printf.sprintf "ck-%d" i)))
      done;
      kill_node nodes.(3);
      ignore
        (post_with_retry ~port:nodes.(1).http_port ~path:"/v1/append"
           ~body:(append_body ~req_id:"q3-1" "q3-key"));
      let st_read3, _ = http_req ~port:nodes.(2).http_port ~meth:"GET" ~path:"/v1/entity?type=order&key=q3-key" () in
      assert_true "linearizable read succeeds on 3/5 quorum" (st_read3 = 200);
      Printf.printf "  [PASS] 3/5 quorum survives 2 SIGKILLs, WAL compaction & linearizable reads\n%!";
      (* 5. Kill node 3 -> 2/5 minority must return 503 for BOTH writes and linearizable reads, 200 for ?stale=true. *)
      kill_node nodes.(2);
      Unix.sleepf 0.8;
      let st_w2, _ =
        http_req ~port:nodes.(0).http_port ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~req_id:"min-w" "min-k") ()
      in
      assert_true "minority write returns 503" (st_w2 = 503);
      let st_r2, _ = http_req ~port:nodes.(0).http_port ~meth:"GET" ~path:"/v1/entity?type=order&key=q3-key" () in
      assert_true "minority linearizable read returns 503" (st_r2 = 503);
      let st_stale, _ = http_req ~port:nodes.(0).http_port ~meth:"GET" ~path:"/v1/entity?type=order&key=q3-key&stale=true" () in
      assert_true "opt-in stale read returns 200 on minority" (st_stale = 200);
      Printf.printf "  [PASS] 2/5 minority fails closed with HTTP 503 on writes & linearizable reads (stale opt-in 200)\n%!";
      (* 6. Restart nodes 3, 4, 5 -> recover quorum, stream snapshot to node 5, verify 5/5 BLAKE2B-256 parity! *)
      spawn_node ~lineage ~peers_arg nodes.(2);
      spawn_node ~lineage ~peers_arg nodes.(3);
      spawn_node ~lineage ~peers_arg nodes.(4);
      wait_health nodes.(2);
      wait_health nodes.(3);
      wait_health nodes.(4);
      ignore
        (post_with_retry ~port:nodes.(4).http_port ~path:"/v1/append"
           ~body:(append_body ~req_id:"post-recover" "pr-key"));
      let deadline = Unix.gettimeofday () +. 12.0 in
      let rec wait_parity () =
        let ds = Array.map verify_digest nodes in
        let d0 = ds.(0) in
        let _, lsn0, _ = d0 in
        if lsn0 >= 17L && Array.for_all (fun d -> d = d0) ds then d0
        else if Unix.gettimeofday () >= deadline then
          failwith "5-node verify digest parity timed out"
        else (Unix.sleepf 0.15; wait_parity ())
      in
      let recs, lsn, dig = wait_parity () in
      Printf.printf "  [PASS] 5/5 restart + snapshot recovery digest parity (records=%Ld lsn=%Ld blake2b=%s)\n%!"
        recs lsn (String.sub dig 0 16);
      (* 7. Corrupt Raft WAL fails closed on startup. *)
      kill_node nodes.(4);
      let sp = Filename.concat (Filename.concat nodes.(4).dir "raft") "raft_state.rcl" in
      let fd = Unix.openfile sp [ Unix.O_RDWR ] 0o644 in
      ignore (Unix.lseek fd 10 Unix.SEEK_SET);
      ignore (Unix.write_substring fd "\xff\xff\xff" 0 3);
      Unix.close fd;
      spawn_node ~lineage ~peers_arg nodes.(4);
      let pid = Option.get nodes.(4).pid in
      let _, status = Unix.waitpid [] pid in
      nodes.(4).pid <- None;
      assert_true "corrupt raft WAL exits non-zero" (status <> Unix.WEXITED 0);
      Printf.printf "  [PASS] Corrupt raft_state.rcl fails closed on recollectd startup\n%!");
  Printf.printf "ALL FIVE-NODE RAFT CLUSTER TESTS PASSED.\n%!"

let () =
  Random.self_init ();
  run_suite ()
