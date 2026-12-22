(* Unified CLI for launching, observing, controlling, and testing distributed
   Recollect Raft topologies locally and on Kubernetes (kind). *)

open Raft_ctl_http

let default_dir = "/tmp/recollect-local"
let default_cluster = "recollect-raft-demo"
let default_kubeconfig = "/tmp/recollect-raft-kind.kubeconfig"

let usage () =
  print_string
{|Usage: recollect_raft <command> [options]

Local Topology:
  local up      [--nodes 5] [--dir PATH] [--base-port 7421] [--raft-port 7521] [--admin-base-port PORT]
                [--auth-mode off|dev-hs256] [--auth-secret SECRET] [--auth-stream-grant GRANT]
                [--fault-api] [--otel-endpoint URL]
  local down    [--dir PATH] [--clean]
  local kill    <node-id> [--dir PATH]
  local restart <node-id> [--dir PATH]
  local logs    <node-id> [--dir PATH] [--lines 40]
  local test    [--dir PATH] [--suite all|smoke|adversary] [--rounds 40] [--workers 4] [--seed 42] [--token JWT]

Kubernetes (kind) Topology:
  kind up       [--cluster NAME] [--kubeconfig PATH] [--fault-api] [--skip-build]
  kind down     [--cluster NAME] [--kubeconfig PATH]
  kind kill     <node-id> [--cluster NAME] [--kubeconfig PATH]
  kind test     [--cluster NAME] [--kubeconfig PATH] [--suite all|smoke|adversary] [--rounds 40] [--workers 4] [--seed 42]

Observability & Control (targets --dir local by default, or pass --kind, --nodes, --admin-nodes, --token):
  Common flags: [--nodes id@host:port,...] [--admin-nodes id@host:port,...] [--token JWT]
  Token env   : RECOLLECT_TOKEN, UF_RECOLLECT_TOKEN, or UF_TOKEN (used when --token is omitted)
  status        Show live Raft role, leader, term, WAL, LSN, /ready & faults table
  watch         Live-refresh status dashboard [--interval 1.0]
  otel          Inspect OpenTelemetry OTLP metrics or traces [--traces] [--raw] [--node ID]
  soak          Run sustained throughput/latency soak benchmark [--duration 15] [--workers 4] [--faults]
  verify        Verify byte-for-byte BLAKE2B-256 parity across all nodes
  write         Append a durable record (--key K --payload P [--node ID] [--req-id R])
  read          Read an entity (--key K [--node ID] [--stale])
  transfer      Transfer Raft leadership (--target ID)
  snapshot      Force sealed-segment snapshot & WAL compaction ([--node ID])
  partition     Isolate two groups (--a 1,2 --b 3,4,5) [requires --fault-api]
  fault         Inject node faults (--node ID [--drop N] [--dup N] [--delay MS] [--pause|--unpause])
  heal          Clear all injected faults across the cluster
  token         Mint a dev HS256 grant JWT (--sub S --grants "g1 g2" [--secret K | UF_SECRET]
                [--issuer ISS] [--audience AUD] [--ttl 3600])
|}

let parse_int_csv s =
  String.split_on_char ',' s
  |> List.filter (fun x -> String.trim x <> "")
  |> List.map (fun x -> match int_of_string_opt (String.trim x) with Some n -> n | None -> fail ("bad int: " ^ x))

let run_target ~use_kind ~dir ~cluster ~kubeconfig ~nodes_csv_opt ~admin_nodes_csv_opt f =
  let admin_nodes = match admin_nodes_csv_opt with Some csv -> parse_nodes_csv csv | None -> [] in
  match (nodes_csv_opt, use_kind) with
  | Some csv, _ ->
      f ~label:"Recollect Raft Cluster" (merge_admin_nodes ~admin_nodes (parse_nodes_csv csv))
  | None, true ->
      Raft_ctl_kind.with_kind_forwards ~cluster ~kubeconfig (fun nodes ->
          f ~label:(Printf.sprintf "kind Raft Cluster (%s)" cluster) (merge_admin_nodes ~admin_nodes nodes))
  | None, false when admin_nodes <> [] && not (Sys.file_exists (Filename.concat dir "cluster.json")) ->
      f ~label:"Recollect Raft Cluster" (merge_admin_nodes ~admin_nodes [])
  | None, false ->
      let c = Raft_ctl_local.load_cluster ~dir in
      f ~label:(Printf.sprintf "Local Raft Cluster (%s)" dir)
        (merge_admin_nodes ~admin_nodes (List.map fst c.nodes))

let parse_args argv specs =
  let pos = ref [] in
  (try Arg.parse_argv ~current:(ref 0) argv specs (fun s -> pos := s :: !pos) ""
   with Arg.Bad msg -> fail msg | Arg.Help _ -> usage (); exit 0);
  List.rev !pos

let run_local sub argv =
  let dir = ref default_dir and count = ref 5 and base_port = ref 7421 and raft_port = ref 7521 in
  let admin_base_port = ref None and auth_mode = ref None and auth_secret = ref None and auth_stream_grant = ref None in
  let fault_api = ref false and clean = ref false and lines = ref 40 in
  let otel_endpoint = ref (Sys.getenv_opt "OTEL_EXPORTER_OTLP_ENDPOINT") in
  let suite = ref "all" and rounds = ref 40 and workers = ref 4 and seed = ref 42 in
  let stream = ref "uf.events" and lineage = ref "recollect-local-v1" in
  let specs = [
    ("--dir", Arg.Set_string dir, ""); ("--nodes", Arg.Set_int count, "");
    ("--base-port", Arg.Set_int base_port, ""); ("--raft-port", Arg.Set_int raft_port, "");
    ("--admin-base-port", Arg.Int (fun n -> admin_base_port := Some n), "");
    ("--auth-mode", Arg.String (fun s -> auth_mode := Some s), "");
    ("--auth-secret", Arg.String (fun s -> auth_secret := Some s), "");
    ("--auth-stream-grant", Arg.String (fun s -> auth_stream_grant := Some s), "");
    ("--token", Arg.String (fun s -> bearer_token := Some s), "");
    ("--fault-api", Arg.Set fault_api, ""); ("--otel-endpoint", Arg.String (fun s -> otel_endpoint := Some s), "");
    ("--clean", Arg.Set clean, "");
    ("--lines", Arg.Set_int lines, ""); ("--suite", Arg.Set_string suite, "");
    ("--rounds", Arg.Set_int rounds, ""); ("--workers", Arg.Set_int workers, "");
    ("--seed", Arg.Set_int seed, ""); ("--stream", Arg.Set_string stream, "");
    ("--lineage", Arg.Set_string lineage, "");
  ] in
  let pos = parse_args argv specs in
  match sub with
  | "up" ->
      Raft_ctl_local.local_up ~dir:!dir ~count:!count ~base_port:!base_port ~raft_base:!raft_port
        ~admin_base_port:!admin_base_port ~auth_mode:!auth_mode ~auth_secret:!auth_secret
        ~auth_stream_grant:!auth_stream_grant
        ~fault_api:!fault_api ~otel_endpoint:!otel_endpoint ~stream:!stream ~lineage:!lineage
  | "down" -> Raft_ctl_local.local_down ~dir:!dir ~clean:!clean
  | "kill" -> (
      match pos with
      | [ id ] -> Raft_ctl_local.local_kill ~dir:!dir ~node_id:(int_of_string id)
      | _ -> fail "usage: local kill <node-id> [--dir PATH]")
  | "restart" -> (
      match pos with
      | [ id ] -> Raft_ctl_local.local_restart ~dir:!dir ~node_id:(int_of_string id)
      | _ -> fail "usage: local restart <node-id> [--dir PATH]")
  | "logs" -> (
      match pos with
      | [ id ] -> Raft_ctl_local.local_logs ~dir:!dir ~node_id:(int_of_string id) ~lines:!lines
      | _ -> fail "usage: local logs <node-id> [--dir PATH] [--lines 40]")
  | "test" ->
      Raft_ctl_local_test.local_test ~dir:!dir ~suite:!suite ~rounds:!rounds ~workers:!workers ~seed:!seed
  | other -> fail ("unknown local subcommand: " ^ other)

let run_kind sub argv =
  let cluster = ref default_cluster and kubeconfig = ref default_kubeconfig in
  let fault_api = ref false and skip_build = ref false and local_port = ref 17420 in
  let suite = ref "all" and rounds = ref 40 and workers = ref 4 and seed = ref 42 in
  let specs = [
    ("--cluster", Arg.Set_string cluster, ""); ("--kubeconfig", Arg.Set_string kubeconfig, "");
    ("--fault-api", Arg.Set fault_api, ""); ("--skip-build", Arg.Set skip_build, "");
    ("--local-port", Arg.Set_int local_port, ""); ("--suite", Arg.Set_string suite, "");
    ("--rounds", Arg.Set_int rounds, ""); ("--workers", Arg.Set_int workers, "");
    ("--seed", Arg.Set_int seed, "");
  ] in
  let pos = parse_args argv specs in
  match sub with
  | "up" ->
      Raft_ctl_kind.kind_up ~cluster:!cluster ~kubeconfig:!kubeconfig ~fault_api:!fault_api
        ~skip_build:!skip_build
  | "down" -> Raft_ctl_kind.kind_down ~cluster:!cluster ~kubeconfig:!kubeconfig
  | "kill" -> (
      match pos with
      | [ id ] -> Raft_ctl_kind.kind_kill ~cluster:!cluster ~kubeconfig:!kubeconfig ~node_id:(int_of_string id)
      | _ -> fail "usage: kind kill <node-id> [--cluster NAME] [--kubeconfig PATH]")
  | "test" ->
      Raft_ctl_kind.kind_test ~cluster:!cluster ~kubeconfig:!kubeconfig ~suite:!suite
        ~rounds:!rounds ~workers:!workers ~seed:!seed ~local_port:!local_port
  | other -> fail ("unknown kind subcommand: " ^ other)

let run_ctl cmd argv =
  let use_kind = ref false and dir = ref default_dir and cluster = ref default_cluster in
  let kubeconfig = ref default_kubeconfig and nodes_opt = ref None and admin_nodes_opt = ref None and node_opt = ref None in
  let interval = ref 1.0 and key = ref "" and payload = ref "" and req_id = ref None in
  let entity_type = ref "kv" and stale = ref false and target_id = ref 0 in
  let side_a = ref "" and side_b = ref "" and drop = ref None and dup = ref None in
  let delay = ref None and pause = ref None and show_traces = ref false and raw = ref false in
  let duration = ref 15 and workers = ref 4 and with_faults = ref false in
  let specs = [
    ("--kind", Arg.Set use_kind, ""); ("--dir", Arg.Set_string dir, "");
    ("--cluster", Arg.Set_string cluster, ""); ("--kubeconfig", Arg.Set_string kubeconfig, "");
    ("--nodes", Arg.String (fun s -> nodes_opt := Some s), "");
    ("--admin-nodes", Arg.String (fun s -> admin_nodes_opt := Some s), "");
    ("--token", Arg.String (fun s -> bearer_token := Some s), "");
    ("--node", Arg.Int (fun n -> node_opt := Some n), "");
    ("--traces", Arg.Set show_traces, ""); ("--raw", Arg.Set raw, "");
    ("--duration", Arg.Set_int duration, ""); ("--workers", Arg.Set_int workers, "");
    ("--faults", Arg.Set with_faults, "");
    ("--interval", Arg.Set_float interval, ""); ("--key", Arg.Set_string key, "");
    ("--payload", Arg.Set_string payload, ""); ("--req-id", Arg.String (fun s -> req_id := Some s), "");
    ("--type", Arg.Set_string entity_type, ""); ("--stale", Arg.Set stale, "");
    ("--target", Arg.Set_int target_id, ""); ("--a", Arg.Set_string side_a, "");
    ("--b", Arg.Set_string side_b, ""); ("--drop", Arg.Int (fun n -> drop := Some n), "");
    ("--dup", Arg.Int (fun n -> dup := Some n), ""); ("--delay", Arg.Int (fun n -> delay := Some n), "");
    ("--pause", Arg.Unit (fun () -> pause := Some true), "");
    ("--unpause", Arg.Unit (fun () -> pause := Some false), "");
  ] in
  let pos = parse_args argv specs in
  run_target ~use_kind:!use_kind ~dir:!dir ~cluster:!cluster ~kubeconfig:!kubeconfig
    ~nodes_csv_opt:!nodes_opt ~admin_nodes_csv_opt:!admin_nodes_opt
    (fun ~label nodes ->
      match cmd with
      | "status" -> print_status_table ~label nodes
      | "watch" -> cmd_watch ~label ~interval_s:!interval nodes
      | "otel" -> Raft_ctl_otel.cmd_otel nodes ~node_opt:!node_opt ~show_traces:!show_traces ~raw:!raw
      | "soak" -> Raft_ctl_soak.cmd_soak ~duration_s:!duration ~workers:!workers ~with_faults:!with_faults nodes
      | "verify" -> cmd_verify nodes
      | "write" ->
          if !key = "" || !payload = "" then fail "write requires --key K --payload P";
          cmd_write nodes ~node_opt:!node_opt ~key:!key ~payload:!payload ~req_id:!req_id ~entity_type:!entity_type
      | "read" ->
          if !key = "" then fail "read requires --key K";
          cmd_read nodes ~node_opt:!node_opt ~key:!key ~entity_type:!entity_type ~stale:!stale
      | "transfer" ->
          let tid = match (!target_id, pos) with n, _ when n > 0 -> n | _, [ s ] -> int_of_string s | _ -> fail "transfer requires --target ID" in
          cmd_transfer nodes ~target_id:tid
      | "snapshot" -> cmd_snapshot nodes ~node_opt:!node_opt
      | "partition" ->
          if !side_a = "" || !side_b = "" then fail "partition requires --a 1,2 --b 3,4,5";
          cmd_partition nodes ~side_a:(parse_int_csv !side_a) ~side_b:(parse_int_csv !side_b)
      | "fault" ->
          let target = pick_node nodes !node_opt in
          let fields = ref [] in
          Option.iter (fun n -> fields := ("drop_pct", Recollect.Http_json.JInt (Int64.of_int n)) :: !fields) !drop;
          Option.iter (fun n -> fields := ("dup_pct", Recollect.Http_json.JInt (Int64.of_int n)) :: !fields) !dup;
          Option.iter (fun n -> fields := ("delay_ms", Recollect.Http_json.JInt (Int64.of_int n)) :: !fields) !delay;
          Option.iter (fun b -> fields := ("paused", Recollect.Http_json.JBool b) :: !fields) !pause;
          if !fields = [] then fail "fault requires at least one of --drop, --dup, --delay, --pause, --unpause";
          post_fault target (Recollect.Http_json.json_to_string (Recollect.Http_json.JObject !fields))
      | "heal" -> cmd_heal nodes
      | other -> fail ("unknown command: " ^ other))

let run_token argv =
  let sub = ref "dev-operator" and grants = ref "recollect:read recollect:write recollect:admin:read" in
  let secret = ref (Sys.getenv_opt "UF_SECRET") and issuer = ref "uf-local" and audience = ref "recollect" and ttl = ref 3600 in
  let specs = [
    ("--sub", Arg.Set_string sub, ""); ("--grants", Arg.Set_string grants, "");
    ("--secret", Arg.String (fun s -> secret := Some s), ""); ("--issuer", Arg.Set_string issuer, "");
    ("--audience", Arg.Set_string audience, ""); ("--ttl", Arg.Set_int ttl, "");
  ] in
  ignore (parse_args argv specs);
  let sec = match !secret with Some s when s <> "" -> s | _ -> fail "token requires --secret or UF_SECRET (>= 32 bytes)" in
  let scopes = String.split_on_char ' ' !grants |> List.filter (fun s -> String.trim s <> "") in
  match Recollect.Grant_jwt.sign_hs256 ~secret:sec ~issuer:!issuer ~audience:!audience ~subject:!sub ~scopes ~ttl_s:!ttl () with
  | Ok tok -> print_endline tok
  | Error e -> fail e

let () =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let argc = Array.length Sys.argv in
  if argc < 2 || Sys.argv.(1) = "-h" || Sys.argv.(1) = "--help" || Sys.argv.(1) = "help" then (
    usage ();
    exit 0);
  match Sys.argv.(1) with
  | "token" -> run_token (Array.concat [ [| "recollect_raft token" |]; Array.sub Sys.argv 2 (argc - 2) ])
  | "local" when argc >= 3 ->
      run_local Sys.argv.(2) (Array.concat [ [| "recollect_raft local" |]; Array.sub Sys.argv 3 (argc - 3) ])
  | "kind" when argc >= 3 ->
      run_kind Sys.argv.(2) (Array.concat [ [| "recollect_raft kind" |]; Array.sub Sys.argv 3 (argc - 3) ])
  | ("local" | "kind") -> usage (); exit 1
  | cmd ->
      run_ctl cmd (Array.concat [ [| "recollect_raft " ^ cmd |]; Array.sub Sys.argv 2 (argc - 2) ])
