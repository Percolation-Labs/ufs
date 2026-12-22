(* Local multi-process smoke and adversary test runners for recollect_raft. *)

open Recollect
open Http_json
open Raft_ctl_http

let run_local_smoke (c : Raft_ctl_local.local_cluster) =
  Raft_ctl_local.with_cluster_token c (fun () ->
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
      | Ok (code, b) -> fail (Printf.sprintf "append HTTP %d on node %d: %s" code n.id b)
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
      Raft_ctl_local.local_kill ~dir:c.dir ~node_id:follower.id;
      Unix.sleepf 0.6;
      Raft_ctl_local.local_restart ~dir:c.dir ~node_id:follower.id);
    let after_hash =
      match http_req leader ~meth:"GET" ~path:(Printf.sprintf "/v1/reconstruct?known_at=%Ld&valid_at=2" lsn2) () with
      | Ok (200, b) -> Option.value (Option.bind (jparse b) (jstr "canonical_hash")) ~default:""
      | _ -> fail "reconstruct after failover failed"
    in
    if before_hash <> after_hash then fail "temporal canonical_hash changed across failover";
    cmd_verify nodes;
    Printf.printf "[PASS] Local smoke passed (follower forwarding, dedup, leader transfer, SIGKILL+restart, parity)\n%!")

let run_local_adversary (c : Raft_ctl_local.local_cluster) ~rounds ~workers ~seed =
  if not c.fault_api then
    fail "local cluster was started without --fault-api; restart with 'local up --fault-api'";
  Raft_ctl_local.with_cluster_token c (fun () ->
    let nodes = List.map fst c.nodes in
    let exe = Raft_ctl_local.find_bin "raft_adversary.exe" in
    let admin_part =
      match admin_nodes_csv nodes with
      | Some csv -> " --admin-nodes " ^ Filename.quote csv
      | None -> ""
    in
    let tok_part =
      match !bearer_token with
      | Some t when String.trim t <> "" -> " --token " ^ Filename.quote (String.trim t)
      | _ -> ""
    in
    let cmd =
      Printf.sprintf "%s --nodes %s%s%s --rounds %d --workers %d --seed %d"
        (Filename.quote exe) (Filename.quote (nodes_csv nodes)) admin_part tok_part rounds workers seed
    in
    Printf.printf "Running: %s\n%!" cmd;
    let rc = Sys.command cmd in
    if rc <> 0 then fail (Printf.sprintf "raft_adversary failed with exit code %d" rc))

let local_test ~dir ~suite ~rounds ~workers ~seed =
  let c = Raft_ctl_local.load_cluster ~dir in
  match suite with
  | "smoke" -> run_local_smoke c
  | "adversary" -> run_local_adversary c ~rounds ~workers ~seed
  | "all" ->
      run_local_smoke c;
      run_local_adversary c ~rounds ~workers ~seed
  | other -> fail ("unknown --suite (use smoke, adversary, or all): " ^ other)
