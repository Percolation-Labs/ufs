(* Kubernetes / kind 5-node Raft topology manager, port-forwarder & test runner. *)

open Raft_ctl_http

let run_cmd_exn cmd =
  Printf.printf "+ %s\n%!" cmd;
  let rc = Sys.command cmd in
  if rc <> 0 then fail (Printf.sprintf "command failed (exit %d): %s" rc cmd)

let cmd_ok cmd = Sys.command (cmd ^ " >/dev/null 2>&1") = 0

let require_tool name =
  if not (cmd_ok ("command -v " ^ name)) then
    fail (Printf.sprintf "required tool '%s' not found on PATH" name)

let repo_file rel =
  if Sys.file_exists rel then rel
  else if Sys.file_exists (Filename.concat ".." rel) then Filename.concat ".." rel
  else fail ("cannot locate " ^ rel ^ " (run from the ufs repository root)")

let context_of cluster = "kind-" ^ cluster

let port_free port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
      try
        Unix.setsockopt fd Unix.SO_REUSEADDR true;
        Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
        true
      with Unix.Unix_error _ -> false)

let pick_free_base_port requested =
  let rec probe base tries =
    if tries <= 0 then fail "unable to find 6 consecutive free loopback ports for kind port-forward"
    else if List.init 6 (fun i -> base + i) |> List.for_all port_free then base
    else probe (base + 10) (tries - 1)
  in
  let start = if requested > 0 then requested else 17420 in
  probe start 50

let with_kind_forwards ~cluster ~kubeconfig ?(base_port = 0) f =
  require_tool "kubectl";
  let base_port = pick_free_base_port base_port in
  let ctx = context_of cluster in
  let env = Printf.sprintf "KUBECONFIG=%s" (Filename.quote kubeconfig) in
  let pids = ref [] in
  let nodes =
    List.init 5 (fun ord ->
        let id = ord + 1 and lport = base_port + ord + 1 in
        let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
        let args =
          [|
            "kubectl"; "--kubeconfig"; kubeconfig; "--context"; ctx;
            "-n"; "recollect"; "port-forward";
            Printf.sprintf "pod/recollect-raft-%d" ord;
            Printf.sprintf "%d:7420" lport;
          |]
        in
        let pid = Unix.create_process "kubectl" args devnull devnull devnull in
        Unix.close devnull;
        pids := pid :: !pids;
        { id; host = "127.0.0.1"; http_port = lport; admin = None; raft_port = 7520 })
  in
  ignore env;
  let cleanup () =
    List.iter (fun pid -> try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ()) !pids;
    Unix.sleepf 0.1;
    List.iter (fun pid -> try ignore (Unix.waitpid [ Unix.WNOHANG ] pid) with Unix.Unix_error _ -> ()) !pids
  in
  Fun.protect ~finally:cleanup (fun () ->
      let deadline = Unix.gettimeofday () +. 20.0 in
      let wait_one n =
        let rec loop () =
          match http_req ~timeout:1.0 n ~meth:"GET" ~path:"/health" () with
          | Ok (200, _) -> ()
          | _ when Unix.gettimeofday () < deadline -> Unix.sleepf 0.15; loop ()
          | _ -> ()
        in
        loop ()
      in
      List.iter wait_one nodes;
      f nodes)

let patch_fault_api ~kubeconfig ~ctx =
  let patch =
    {|[{"op":"add","path":"/spec/template/spec/containers/0/args/-","value":"--raft-fault-api"}]|}
  in
  let cmd =
    Printf.sprintf
      "KUBECONFIG=%s kubectl --context %s -n recollect patch statefulset recollect-raft --type=json -p %s"
      (Filename.quote kubeconfig) (Filename.quote ctx) (Filename.quote patch)
  in
  run_cmd_exn cmd

let kind_up ~cluster ~kubeconfig ~fault_api ~skip_build =
  require_tool "docker";
  require_tool "kind";
  require_tool "kubectl";
  if not (cmd_ok "docker info") then fail "Docker daemon is not running";
  let dockerfile = repo_file "deploy/kubernetes/dockerfile"
  and kind_cfg = repo_file "deploy/kubernetes/raft-kind.yaml"
  and manifest = repo_file "deploy/kubernetes/raft-manifest.yaml" in
  let ctx = context_of cluster in
  if not skip_build then
    run_cmd_exn (Printf.sprintf "docker build -f %s -t recollect:local ." (Filename.quote dockerfile));
  if not (cmd_ok (Printf.sprintf "kind get clusters | grep -qx %s" (Filename.quote cluster))) then
    run_cmd_exn
      (Printf.sprintf "kind create cluster --name %s --kubeconfig %s --config %s"
         (Filename.quote cluster) (Filename.quote kubeconfig) (Filename.quote kind_cfg))
  else
    run_cmd_exn
      (Printf.sprintf "kind export kubeconfig --name %s --kubeconfig %s"
         (Filename.quote cluster) (Filename.quote kubeconfig));
  run_cmd_exn (Printf.sprintf "kind load docker-image recollect:local --name %s" (Filename.quote cluster));
  run_cmd_exn
    (Printf.sprintf "KUBECONFIG=%s kubectl --context %s apply -f %s"
       (Filename.quote kubeconfig) (Filename.quote ctx) (Filename.quote manifest));
  if fault_api then patch_fault_api ~kubeconfig ~ctx;
  run_cmd_exn
    (Printf.sprintf "KUBECONFIG=%s kubectl --context %s -n recollect rollout status statefulset/recollect-raft --timeout=240s"
       (Filename.quote kubeconfig) (Filename.quote ctx));
  with_kind_forwards ~cluster ~kubeconfig (fun nodes ->
      print_status_table ~label:(Printf.sprintf "kind Raft Cluster (%s)" cluster) nodes);
  Printf.printf "\nNext commands:\n";
  Printf.printf "  Watch live : dune exec bin/recollect_raft.exe -- watch --kind --cluster %s --kubeconfig %s\n"
    cluster kubeconfig;
  Printf.printf "  Run tests  : dune exec bin/recollect_raft.exe -- kind test --cluster %s --kubeconfig %s --suite %s\n"
    cluster kubeconfig (if fault_api then "all" else "smoke");
  Printf.printf "  Teardown   : dune exec bin/recollect_raft.exe -- kind down --cluster %s --kubeconfig %s\n%!"
    cluster kubeconfig

let kind_down ~cluster ~kubeconfig =
  require_tool "kind";
  run_cmd_exn (Printf.sprintf "kind delete cluster --name %s" (Filename.quote cluster));
  (try if Sys.file_exists kubeconfig then Sys.remove kubeconfig with Sys_error _ -> ());
  Printf.printf "Deleted kind cluster '%s'\n%!" cluster

let kind_kill ~cluster ~kubeconfig ~node_id =
  if node_id < 1 || node_id > 5 then fail "kind node ID must be 1..5";
  require_tool "kubectl";
  let ctx = context_of cluster and pod = Printf.sprintf "recollect-raft-%d" (node_id - 1) in
  run_cmd_exn
    (Printf.sprintf "KUBECONFIG=%s kubectl --context %s -n recollect delete pod %s --wait=true"
       (Filename.quote kubeconfig) (Filename.quote ctx) pod);
  run_cmd_exn
    (Printf.sprintf "KUBECONFIG=%s kubectl --context %s -n recollect rollout status statefulset/recollect-raft --timeout=240s"
       (Filename.quote kubeconfig) (Filename.quote ctx))

let kind_test ~cluster ~kubeconfig ~suite ~rounds ~workers ~seed ~local_port =
  require_tool "kubectl";
  let local_port = pick_free_base_port local_port in
  let ctx = context_of cluster in
  let smoke = repo_file "deploy/kubernetes/raft-smoke.sh" in
  let adv_exe = Raft_ctl_local.find_bin "raft_adversary.exe" in
  match suite with
  | "smoke" ->
      run_cmd_exn
        (Printf.sprintf "KUBECONFIG=%s sh %s %s %d"
           (Filename.quote kubeconfig) (Filename.quote smoke) (Filename.quote ctx) local_port)
  | "all" ->
      let adv_cmd =
        Printf.sprintf "%s --nodes \"$RAFT_NODES\" --rounds %d --workers %d --seed %d"
          (Filename.quote adv_exe) rounds workers seed
      in
      run_cmd_exn
        (Printf.sprintf "KUBECONFIG=%s RAFT_ADVERSARY_CMD=%s sh %s %s %d"
           (Filename.quote kubeconfig) (Filename.quote adv_cmd) (Filename.quote smoke)
           (Filename.quote ctx) local_port)
  | "adversary" ->
      with_kind_forwards ~cluster ~kubeconfig ~base_port:local_port (fun nodes ->
          run_cmd_exn
            (Printf.sprintf "%s --nodes %s --rounds %d --workers %d --seed %d"
               (Filename.quote adv_exe) (Filename.quote (nodes_csv nodes)) rounds workers seed))
  | other -> fail ("unknown --suite (use smoke, adversary, or all): " ^ other)
