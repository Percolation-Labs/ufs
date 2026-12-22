(* Local multi-process Raft topology manager and smoke/adversary test runner. *)

open Recollect
open Http_json
open Raft_ctl_http

type local_cluster = {
  dir : string;
  lineage : string;
  stream : string;
  fault_api : bool;
  otel_endpoint : string option;
  nodes : (node * int) list;
}

let state_path dir = Filename.concat dir "cluster.json"

let rec mkdir_p path =
  if path = "" || path = "/" || path = "." || Sys.file_exists path then ()
  else (
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let find_bin name =
  let candidates =
    [
      Filename.concat (Filename.dirname Sys.executable_name) name;
      Filename.concat "_build/default/bin" name;
      Filename.concat "../_build/default/bin" name;
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> fail (Printf.sprintf "cannot locate %s (run 'dune build' first)" name)

let save_cluster c =
  mkdir_p c.dir;
  let j =
    JObject
      [
        ("dir", JString c.dir);
        ("lineage", JString c.lineage);
        ("stream", JString c.stream);
        ("fault_api", JBool c.fault_api);
        ("otel_endpoint", match c.otel_endpoint with Some ep -> JString ep | None -> JNull);
        ( "nodes",
          JArray
            (List.map
               (fun (n, pid) ->
                 JObject
                   [
                     ("id", JInt (Int64.of_int n.id));
                     ("host", JString n.host);
                     ("http_port", JInt (Int64.of_int n.http_port));
                     ("raft_port", JInt (Int64.of_int n.raft_port));
                     ("pid", JInt (Int64.of_int pid));
                   ])
               c.nodes) );
      ]
  in
  Out_channel.with_open_text (state_path c.dir) (fun oc -> output_string oc (json_to_string j ^ "\n"))

let load_cluster ~dir =
  let p = state_path dir in
  if not (Sys.file_exists p) then
    fail (Printf.sprintf "no local cluster found at %s (run 'recollect_raft local up' first)" dir);
  let raw = In_channel.with_open_text p In_channel.input_all in
  match jparse raw with
  | None -> fail ("corrupt cluster state file: " ^ p)
  | Some j ->
      let lineage = Option.value (jstr "lineage" j) ~default:"recollect-local-v1"
      and stream = Option.value (jstr "stream" j) ~default:"uf.events"
      and fault_api = Option.value (jbool "fault_api" j) ~default:false
      and otel_endpoint = jstr "otel_endpoint" j in
      let parse_item nj =
        match (jint "id" nj, jstr "host" nj, jint "http_port" nj, jint "raft_port" nj, jint "pid" nj) with
        | Some id, Some host, Some http_port, Some raft_port, Some pid ->
            Some ({ id; host; http_port; raft_port }, pid)
        | _ -> None
      in
      let nodes = jlist "nodes" j |> List.filter_map parse_item in
      { dir; lineage; stream; fault_api; otel_endpoint; nodes }

let spawn_node ~dir ~lineage ~stream ~fault_api ~otel_endpoint ~peers (n : node) =
  let exe = find_bin "recollectd.exe" in
  let ndir = Filename.concat dir (Printf.sprintf "node-%d" n.id) in
  mkdir_p ndir;
  let log_path = Filename.concat dir (Printf.sprintf "node-%d.log" n.id) in
  let log_fd = Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644 in
  let peers_arg =
    String.concat ","
      (List.map (fun p -> Printf.sprintf "%d@%s:%d" p.id p.host p.raft_port) peers)
  in
  let args =
    [
      exe;
      "--host"; n.host;
      "--port"; string_of_int n.http_port;
      "--dir"; ndir;
      "--stream"; stream;
      "--max-segment-bytes"; "4096";
      "--raft-id"; string_of_int n.id;
      "--raft-port"; string_of_int n.raft_port;
      "--raft-lineage"; lineage;
      "--raft-peers"; peers_arg;
      "--raft-compact-after"; "32";
    ]
    @ (if fault_api then [ "--raft-fault-api" ] else [])
    @ (match otel_endpoint with Some ep when String.trim ep <> "" -> [ "--otel-endpoint"; ep ] | _ -> [])
  in
  let pid = Unix.create_process exe (Array.of_list args) Unix.stdin log_fd log_fd in
  Unix.close log_fd;
  pid

let wait_cluster_ready ?(timeout_s = 15.0) nodes =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let all_ready () =
    List.for_all
      (fun n ->
        match http_req ~timeout:1.0 n ~meth:"GET" ~path:"/ready" () with
        | Ok (200, _) -> true
        | _ -> false)
      nodes
  in
  let rec loop () =
    if all_ready () && find_leader nodes <> None then ()
    else if Unix.gettimeofday () >= deadline then
      fail "timed out waiting for local Raft cluster leader election and /ready"
    else (Unix.sleepf 0.1; loop ())
  in
  loop ()

let stop_pid sig_ pid =
  if pid > 0 then try Unix.kill pid sig_ with Unix.Unix_error _ -> ()

let local_down ~dir ~clean =
  if Sys.file_exists (state_path dir) then (
    let c = load_cluster ~dir in
    List.iter (fun (_, pid) -> stop_pid Sys.sigterm pid) c.nodes;
    Unix.sleepf 0.25;
    List.iter (fun (_, pid) -> stop_pid Sys.sigkill pid) c.nodes;
    Printf.printf "Stopped %d local recollectd processes (%s)\n%!" (List.length c.nodes) dir);
  if clean then (
    rm_rf dir;
    Printf.printf "Removed %s\n%!" dir)

let local_up ~dir ~count ~base_port ~raft_base ~fault_api ~otel_endpoint ~stream ~lineage =
  if count < 1 || count > 9 then fail "--nodes must be between 1 and 9";
  if Sys.file_exists (state_path dir) then local_down ~dir ~clean:false;
  mkdir_p dir;
  let nodes =
    List.init count (fun i ->
        { id = i + 1; host = "127.0.0.1"; http_port = base_port + i; raft_port = raft_base + i })
  in
  let spawned =
    List.map (fun n -> (n, spawn_node ~dir ~lineage ~stream ~fault_api ~otel_endpoint ~peers:nodes n)) nodes
  in
  save_cluster { dir; lineage; stream; fault_api; otel_endpoint; nodes = spawned };
  wait_cluster_ready nodes;
  print_status_table ~label:(Printf.sprintf "Local Raft Cluster (%s)" dir) nodes;
  Printf.printf "\nNext commands:\n";
  Printf.printf "  Watch live : dune exec bin/recollect_raft.exe -- watch --dir %s\n" dir;
  Printf.printf "  Run tests  : dune exec bin/recollect_raft.exe -- local test --dir %s --suite %s\n"
    dir (if fault_api then "all" else "smoke");
  Printf.printf "  Stop clean : dune exec bin/recollect_raft.exe -- local down --dir %s --clean\n%!" dir

let local_kill ~dir ~node_id =
  let c = load_cluster ~dir in
  match List.find_opt (fun (n, _) -> n.id = node_id) c.nodes with
  | None -> fail (Printf.sprintf "node %d not found in %s" node_id dir)
  | Some (_, pid) ->
      stop_pid Sys.sigkill pid;
      Printf.printf "Sent SIGKILL to local node %d (pid %d)\n%!" node_id pid

let local_restart ~dir ~node_id =
  let c = load_cluster ~dir in
  let peers = List.map fst c.nodes in
  let updated = ref false in
  let next_nodes =
    List.map
      (fun (n, pid) ->
        if n.id <> node_id then (n, pid)
        else (
          updated := true;
          stop_pid Sys.sigterm pid;
          Unix.sleepf 0.15;
          let new_pid =
            spawn_node ~dir:c.dir ~lineage:c.lineage ~stream:c.stream ~fault_api:c.fault_api
              ~otel_endpoint:c.otel_endpoint ~peers n
          in
          Printf.printf "Restarted local node %d (pid %d)\n%!" node_id new_pid;
          (n, new_pid)))
      c.nodes
  in
  if not !updated then fail (Printf.sprintf "node %d not found in %s" node_id dir);
  save_cluster { c with nodes = next_nodes };
  wait_cluster_ready peers

let local_logs ~dir ~node_id ~lines =
  let p = Filename.concat dir (Printf.sprintf "node-%d.log" node_id) in
  if not (Sys.file_exists p) then fail ("log file not found: " ^ p);
  let all = In_channel.with_open_text p In_channel.input_all |> String.split_on_char '\n' in
  let drop = max 0 (List.length all - lines) in
  List.iteri (fun i line -> if i >= drop && line <> "" then print_endline line) all

let run_local_smoke c =
  let nodes = List.map fst c.nodes in
  Printf.printf "=== Local Raft Smoke Test (%d nodes) ===\n%!" (List.length nodes);
  let leader = match find_leader nodes with Some n -> n | None -> fail "no leader elected" in
  let follower = List.find_opt (fun n -> n.id <> leader.id) nodes |> Option.value ~default:leader in
  let stamp = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
  let req1 = Printf.sprintf "local-smoke-%Ld-1" stamp and req2 = Printf.sprintf "local-smoke-%Ld-2" stamp in
  let mk rid k v =
    json_to_string (JObject [
      ("request_id", JString rid); ("schema", JString "uf.local:smoke@1"); ("author", JString "cli:smoke");
      ("entity_type", JString "smoke"); ("key", JString k); ("commit_ts_ms", JInt 1L);
      ("valid_from_ms", JInt 1L); ("payload", JString v) ])
  in
  let post_ok n body =
    match http_req ~timeout:5.0 n ~meth:"POST" ~path:"/v1/append" ~body () with
    | Ok (200, b) -> Option.get (jparse b)
    | Ok (c, b) -> fail (Printf.sprintf "append HTTP %d on node %d: %s" c n.id b)
    | Error e -> fail ("append error: " ^ e)
  in
  let r1 = post_ok follower (mk req1 "quorum" "v1") in
  let r2 = post_ok leader (mk req2 "transfer" "v2") in
  let lsn2 = Option.get (jint64 "lsn" r2) in
  let dup = post_ok leader (mk req1 "quorum" "v1") in
  if jbool "deduplicated" dup <> Some true then fail "retry did not return deduplicated=true";
  if jint64 "lsn" dup <> jint64 "lsn" r1 then fail "dedup LSN mismatch";
  let before_hash =
    match http_req follower ~meth:"GET" ~path:(Printf.sprintf "/v1/reconstruct?known_at=%Ld&valid_at=2" lsn2) () with
    | Ok (200, b) -> Option.value (Option.bind (jparse b) (jstr "canonical_hash")) ~default:""
    | _ -> fail "reconstruct before failover failed"
  in
  if before_hash = "" then fail "empty canonical_hash";
  if List.length nodes >= 3 then (
    cmd_transfer nodes ~target_id:follower.id;
    let deadline = Unix.gettimeofday () +. 8.0 in
    let rec wait_new () =
      match find_leader nodes with
      | Some l when l.id = follower.id -> ()
      | _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.1; wait_new ()
      | _ -> fail "leader transfer did not complete"
    in
    wait_new ();
    local_kill ~dir:c.dir ~node_id:follower.id;
    Unix.sleepf 0.6;
    local_restart ~dir:c.dir ~node_id:follower.id);
  let after_hash =
    match http_req leader ~meth:"GET" ~path:(Printf.sprintf "/v1/reconstruct?known_at=%Ld&valid_at=2" lsn2) () with
    | Ok (200, b) -> Option.value (Option.bind (jparse b) (jstr "canonical_hash")) ~default:""
    | _ -> fail "reconstruct after failover failed"
  in
  if before_hash <> after_hash then fail "temporal canonical_hash changed across failover";
  cmd_verify nodes;
  Printf.printf "[PASS] Local smoke passed (follower forwarding, dedup, leader transfer, SIGKILL+restart, parity)\n%!"

let run_local_adversary c ~rounds ~workers ~seed =
  if not c.fault_api then
    fail "local cluster was started without --fault-api; restart with 'local up --fault-api'";
  let exe = find_bin "raft_adversary.exe" in
  let cmd =
    Printf.sprintf "%s --nodes %s --rounds %d --workers %d --seed %d"
      (Filename.quote exe) (Filename.quote (nodes_csv (List.map fst c.nodes))) rounds workers seed
  in
  Printf.printf "Running: %s\n%!" cmd;
  let rc = Sys.command cmd in
  if rc <> 0 then fail (Printf.sprintf "raft_adversary failed with exit code %d" rc)

let local_test ~dir ~suite ~rounds ~workers ~seed =
  let c = load_cluster ~dir in
  match suite with
  | "smoke" -> run_local_smoke c
  | "adversary" -> run_local_adversary c ~rounds ~workers ~seed
  | "all" ->
      run_local_smoke c;
      run_local_adversary c ~rounds ~workers ~seed
  | other -> fail ("unknown --suite (use smoke, adversary, or all): " ^ other)
