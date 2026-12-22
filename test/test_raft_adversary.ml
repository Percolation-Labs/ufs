(* Live 5+1 node Raft adversarial stress & dynamic membership integration suite. *)

open Recollect

let assert_true msg c = if not c then failwith ("ASSERT FAILED: " ^ msg)

let reserve_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let port = match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | _ -> failwith "port" in
  Unix.close fd; port

let make_temp_dir prefix =
  let dir = Printf.sprintf "%s/%s-%d-%d" (Filename.get_temp_dir_name ()) prefix (Unix.getpid ()) (Random.int 1_000_000) in
  Unix.mkdir dir 0o755; dir

let http_req ~port ~meth ~path ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO 6.0;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO 4.0;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let req =
      Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
        meth path port (String.length body) body
    in
    let rec send off =
      if off < String.length req then
        match Unix.write_substring fd req off (String.length req - off) with
        | n -> send (off + n)
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> send off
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
    let rec find i =
      if i + 3 >= String.length raw then None
      else if String.sub raw i 4 = "\r\n\r\n" then Some i
      else find (i + 1)
    in
    match find 0 with
    | None -> (0, raw)
    | Some idx ->
        let hdr = String.sub raw 0 idx and b = String.sub raw (idx + 4) (String.length raw - idx - 4) in
        let line = List.hd (String.split_on_char '\r' hdr) in
        let st = match String.split_on_char ' ' line with _ :: code :: _ -> int_of_string code | _ -> 0 in
        (st, b))

let jfield body key =
  match Http_json.Json_parser.parse body with Ok (Http_json.JObject fs) -> List.assoc_opt key fs | _ -> None

let jint_list body key =
  match jfield body key with
  | Some (Http_json.JArray xs) -> List.filter_map (function Http_json.JInt n -> Some (Int64.to_int n) | _ -> None) xs
  | _ -> []

type proc = { id : int; http_port : int; raft_port : int; dir : string; mutable pid : int option }

let recollectd_bin = "../bin/recollectd.exe"
let adversary_bin = "../bin/raft_adversary.exe"

let spawn_node ~lineage ~peers_arg ~fault_api p =
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
  let base =
    [ recollectd_bin; "--host"; "127.0.0.1"; "--port"; string_of_int p.http_port; "--dir"; p.dir;
      "--stream"; "stress"; "--max-segment-bytes"; "512"; "--raft-id"; string_of_int p.id;
      "--raft-port"; string_of_int p.raft_port; "--raft-lineage"; lineage; "--raft-peers"; peers_arg;
      "--raft-compact-after"; "16" ]
  in
  let argv = Array.of_list (if fault_api then base @ [ "--raft-fault-api" ] else base) in
  let pid = Unix.create_process recollectd_bin argv devnull devnull devnull in
  Unix.close devnull; p.pid <- Some pid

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
    | _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.05; loop ()
    | _ -> failwith ("health timeout node " ^ string_of_int p.id)
    | exception _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.05; loop ()
    | exception _ -> failwith ("connect timeout node " ^ string_of_int p.id)
  in
  loop ()

let find_leader ps =
  let deadline = Unix.gettimeofday () +. 12.0 in
  let rec loop () =
    let found =
      List.find_opt (fun p ->
        match http_req ~port:p.http_port ~meth:"GET" ~path:"/v1/raft/status" () with
        | 200, b -> jfield b "role" = Some (Http_json.JString "leader")
        | _ | (exception _) -> false) ps
    in
    match found with
    | Some l -> l
    | None when Unix.gettimeofday () < deadline -> Unix.sleepf 0.1; loop ()
    | None -> failwith "timed out waiting for Raft leader"
  in
  loop ()

let conf_change_until ~nodes ~action ~target ~check_done =
  let body = Printf.sprintf {|{"action":"%s","node_id":%d,"host":"127.0.0.1","raft_port":%d}|} action target.id target.raft_port in
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec loop () =
    let leader = find_leader nodes in
    match http_req ~port:leader.http_port ~meth:"GET" ~path:"/v1/raft/status" () with
    | 200, sb when check_done (jint_list sb "voters") (jint_list sb "learners") -> ()
    | _ | (exception _) -> (
        let res = try Some (http_req ~port:leader.http_port ~meth:"POST" ~path:"/v1/raft/conf-change" ~body ()) with _ -> None in
        match res with
        | Some (200, resp) when jfield resp "ok" = Some (Http_json.JBool true) -> ()
        | Some ((503 | 409), _) | None when Unix.gettimeofday () < deadline -> Unix.sleepf 0.15; loop ()
        | Some (st, resp) -> failwith (Printf.sprintf "conf-change %s(%d) HTTP %d: %s" action target.id st resp)
        | None -> failwith (Printf.sprintf "conf-change %s(%d) timed out" action target.id))
  in
  loop ()

let wait_status_pred p ~desc pred =
  let deadline = Unix.gettimeofday () +. 12.0 in
  let rec loop () =
    let ok =
      match http_req ~port:p.http_port ~meth:"GET" ~path:"/v1/raft/status" () with
      | 200, b -> pred (jint_list b "voters") (jint_list b "learners")
      | _ | (exception _) -> false
    in
    if ok then ()
    else if Unix.gettimeofday () >= deadline then failwith ("status timeout: " ^ desc)
    else (Unix.sleepf 0.1; loop ())
  in
  loop ()

let post_append_retry ~port ~req_id ~key ~payload =
  let body =
    Printf.sprintf {|{"request_id":"%s","schema":"uf.topic:stress@1","author":"test:adv","entity_type":"kv","key":"%s","valid_from_ms":1000,"payload":"%s"}|}
      req_id key payload
  in
  let deadline = Unix.gettimeofday () +. 10.0 in
  let rec loop () =
    match http_req ~port ~meth:"POST" ~path:"/v1/append" ~body () with
    | 200, resp -> (match jfield resp "lsn" with Some (Http_json.JInt lsn) -> lsn | _ -> failwith ("bad append json: " ^ resp))
    | 503, _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.1; loop ()
    | st, resp -> failwith (Printf.sprintf "POST /v1/append HTTP %d: %s" st resp)
    | exception _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.1; loop ()
  in
  loop ()

let wait_verify_parity ps min_lsn =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let one p =
    match http_req ~port:p.http_port ~meth:"GET" ~path:"/v1/verify" () with
    | 200, b -> (
        match (jfield b "records", jfield b "last_lsn", jfield b "blake2b_256") with
        | Some (Http_json.JInt r), Some (Http_json.JInt l), Some (Http_json.JString d) -> Some (r, l, d)
        | _ -> None)
    | _ | (exception _) -> None
  in
  let rec loop () =
    let res = List.map one ps in
    match res with
    | Some ((_, l0, _) as d0) :: rest when l0 >= min_lsn && List.for_all (fun x -> x = Some d0) rest -> d0
    | _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.15; loop ()
    | _ ->
        let diag =
          List.map2
            (fun p r ->
              let st =
                match http_req ~port:p.http_port ~meth:"GET" ~path:"/v1/raft/status" () with
                | _, b -> b
                | exception exn -> Printexc.to_string exn
              in
              let rs =
                match r with
                | None -> "NONE"
                | Some (rc, ls, dg) -> Printf.sprintf "(%Ld,%Ld,%s)" rc ls (String.sub dg 0 12)
              in
              Printf.sprintf "node%d: verify=%s status=%s" p.id rs st)
            ps res
          |> String.concat "\n"
        in
        failwith ("verify parity timed out across surviving nodes:\n" ^ diag)
  in
  loop ()

let test_fault_api_gate root =
  let dir = Filename.concat root "gate-node" in
  Unix.mkdir dir 0o755;
  let p = { id = 1; http_port = reserve_port (); raft_port = reserve_port (); dir; pid = None } in
  Fun.protect ~finally:(fun () -> kill_node p) (fun () ->
    spawn_node ~lineage:"ufs-gate-check" ~peers_arg:(Printf.sprintf "1@127.0.0.1:%d" p.raft_port) ~fault_api:false p;
    wait_health p;
    let st, resp = http_req ~port:p.http_port ~meth:"POST" ~path:"/v1/raft/faults" ~body:{|{"drop_pct":10}|} () in
    assert_true (Printf.sprintf "fault API without flag must return 403, got %d (%s)" st resp) (st = 403);
    let st_s, b_s = http_req ~port:p.http_port ~meth:"GET" ~path:"/v1/raft/status" () in
    assert_true "status 200 with fault_api_enabled=false" (st_s = 200 && jfield b_s "fault_api_enabled" = Some (Http_json.JBool false)));
  Printf.printf "  [PASS] --raft-fault-api safety gate returns HTTP 403 when disabled\n%!"

let run_suite () =
  Printf.printf "=== Raft Adversarial Stress & 5+1 Membership Suite ===\n%!";
  let root = make_temp_dir "ufs-raft-adv" and lineage = "ufs-raft-adversary-lineage-01" in
  test_fault_api_gate root;
  let mk_node id =
    let dir = Filename.concat root (Printf.sprintf "node-%d" id) in
    Unix.mkdir dir 0o755;
    { id; http_port = reserve_port (); raft_port = reserve_port (); dir; pid = None }
  in
  let nodes = Array.init 6 (fun i -> mk_node (i + 1)) in
  let initial5 = [ nodes.(0); nodes.(1); nodes.(2); nodes.(3); nodes.(4) ] in
  let peers_str ps = ps |> List.map (fun p -> Printf.sprintf "%d@127.0.0.1:%d" p.id p.raft_port) |> String.concat "," in
  let peers5 = peers_str initial5 and peers6 = peers_str (Array.to_list nodes) in
  Fun.protect ~finally:(fun () -> Array.iter kill_node nodes) (fun () ->
    List.iter (spawn_node ~lineage ~peers_arg:peers5 ~fault_api:true) initial5;
    List.iter wait_health initial5;
    ignore (find_leader initial5);
    (* 1. Run standalone raft_adversary CLI against live 5-node cluster. *)
    let http_nodes = initial5 |> List.map (fun p -> Printf.sprintf "%d@127.0.0.1:%d" p.id p.http_port) |> String.concat "," in
    let argv = [| adversary_bin; "--nodes"; http_nodes; "--rounds"; "25"; "--workers"; "4"; "--seed"; "42" |] in
    let pid = Unix.create_process adversary_bin argv Unix.stdin Unix.stdout Unix.stderr in
    let _, status = Unix.waitpid [] pid in
    assert_true "raft_adversary CLI exited 0" (status = Unix.WEXITED 0);
    Printf.printf "  [PASS] raft_adversary stress run passed on 5-node cluster\n%!";
    (* 2. Dynamic membership: spawn node 6 -> add_learner -> add_voter -> verify parity. *)
    let n6 = nodes.(5) in
    spawn_node ~lineage ~peers_arg:peers6 ~fault_api:true n6;
    wait_health n6;
    conf_change_until ~nodes:initial5 ~action:"add_learner" ~target:n6 ~check_done:(fun vs ls -> List.mem 6 vs || List.mem 6 ls);
    conf_change_until ~nodes:initial5 ~action:"add_voter" ~target:n6 ~check_done:(fun vs _ -> List.mem 6 vs);
    wait_status_pred n6 ~desc:"node 6 in voters" (fun vs _ -> List.mem 6 vs);
    let lsn_join = post_append_retry ~port:n6.http_port ~req_id:"post-join-6" ~key:"join-6" ~payload:"joined" in
    ignore (wait_verify_parity (Array.to_list nodes) lsn_join);
    Printf.printf "  [PASS] node 6 joined via add_learner -> add_voter and reached digest parity\n%!";
    (* 3. SIGKILL node 1 -> remove_node 1 -> write new records -> 5/5 surviving parity. *)
    kill_node nodes.(0);
    let survivors = [ nodes.(1); nodes.(2); nodes.(3); nodes.(4); nodes.(5) ] in
    conf_change_until ~nodes:survivors ~action:"remove_node" ~target:nodes.(0)
      ~check_done:(fun vs ls -> (not (List.mem 1 vs)) && not (List.mem 1 ls));
    wait_status_pred n6 ~desc:"node 1 removed" (fun vs _ -> (not (List.mem 1 vs)) && List.length vs = 5);
    let lsn_final = ref lsn_join in
    for i = 1 to 5 do
      let p = List.nth survivors (i mod 5) in
      lsn_final := post_append_retry ~port:p.http_port ~req_id:(Printf.sprintf "post-rm-%d" i)
                     ~key:(Printf.sprintf "rm-k-%d" i) ~payload:(Printf.sprintf "after-remove-%d" i)
    done;
    let recs, lsn, dig = wait_verify_parity survivors !lsn_final in
    let st_e, b_e = http_req ~port:n6.http_port ~meth:"GET" ~path:"/v1/entity?type=kv&key=rm-k-5" () in
    assert_true "node 6 reads post-removal write" (st_e = 200 && jfield b_e "payload" = Some (Http_json.JString "after-remove-5"));
    Printf.printf "  [PASS] SIGKILL node 1 + remove_node 1 -> 5/5 parity (records=%Ld lsn=%Ld blake2b=%s)\n%!" recs lsn (String.sub dig 0 16));
  Printf.printf "ALL RAFT ADVERSARIAL & MEMBERSHIP TESTS PASSED.\n%!"

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Random.self_init ();
  run_suite ()
