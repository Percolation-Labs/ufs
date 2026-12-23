(* Local multi-process Raft topology manager (detached daemons, auth & admin ports). *)

open Recollect
open Http_json
open Raft_ctl_http

type local_cluster = {
  dir : string; lineage : string; stream : string; fault_api : bool;
  otel_endpoint : string option; auth_mode : string option;
  auth_secret : string option; auth_stream_grant : string option;
  admin_base_port : int option; nodes : (node * int) list;
}

let state_path dir = Filename.concat dir "cluster.json"

let rec mkdir_p path =
  if path = "" || path = "/" || path = "." || Sys.file_exists path then ()
  else (mkdir_p (Filename.dirname path); try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path); Unix.rmdir path)
    else Unix.unlink path

let find_bin name =
  let cands = [ Filename.concat (Filename.dirname Sys.executable_name) name;
                Filename.concat "_build/default/bin" name; Filename.concat "../_build/default/bin" name ] in
  match List.find_opt Sys.file_exists cands with
  | Some p -> p | None -> fail (Printf.sprintf "cannot locate %s (run 'dune build' first)" name)

let jopt_str = function Some s when String.trim s <> "" -> JString s | _ -> JNull
let jopt_int = function Some n -> JInt (Int64.of_int n) | None -> JNull

let save_cluster c =
  mkdir_p c.dir;
  let enc_node (n, pid) =
    JObject ([ ("id", JInt (Int64.of_int n.id)); ("host", JString n.host);
               ("http_port", JInt (Int64.of_int n.http_port)); ("raft_port", JInt (Int64.of_int n.raft_port));
               ("pid", JInt (Int64.of_int pid)) ]
             @ match n.admin with Some (_, ap) -> [ ("admin_port", JInt (Int64.of_int ap)) ] | None -> [])
  in
  let j = JObject [
    ("dir", JString c.dir); ("lineage", JString c.lineage); ("stream", JString c.stream);
    ("fault_api", JBool c.fault_api); ("otel_endpoint", jopt_str c.otel_endpoint);
    ("auth_mode", jopt_str c.auth_mode); ("auth_secret", jopt_str c.auth_secret);
    ("auth_stream_grant", jopt_str c.auth_stream_grant); ("admin_base_port", jopt_int c.admin_base_port);
    ("nodes", JArray (List.map enc_node c.nodes)) ] in
  let p = state_path c.dir and perm = if c.auth_secret <> None then 0o600 else 0o644 in
  let fd = Unix.openfile p [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] perm in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
      let s = json_to_string j ^ "\n" in ignore (Unix.write_substring fd s 0 (String.length s)))

let load_cluster ~dir =
  let p = state_path dir in
  if not (Sys.file_exists p) then fail (Printf.sprintf "no local cluster found at %s (run 'recollect_raft local up' first)" dir);
  match jparse (In_channel.with_open_text p In_channel.input_all) with
  | None -> fail ("corrupt cluster state file: " ^ p)
  | Some j ->
      let parse_item nj =
        match (jint "id" nj, jstr "host" nj, jint "http_port" nj, jint "raft_port" nj, jint "pid" nj) with
        | Some id, Some host, Some http_port, Some raft_port, Some pid ->
            Some ({ id; host; http_port; admin = Option.map (fun ap -> (host, ap)) (jint "admin_port" nj); raft_port }, pid)
        | _ -> None
      in
      { dir; lineage = Option.value (jstr "lineage" j) ~default:"recollect-local-v1";
        stream = Option.value (jstr "stream" j) ~default:"uf.events";
        fault_api = Option.value (jbool "fault_api" j) ~default:false;
        otel_endpoint = jstr "otel_endpoint" j; auth_mode = jstr "auth_mode" j;
        auth_secret = jstr "auth_secret" j; auth_stream_grant = jstr "auth_stream_grant" j;
        admin_base_port = jint "admin_base_port" j; nodes = jlist "nodes" j |> List.filter_map parse_item }

let spawn_detached exe args log_path =
  flush_all ();
  match Unix.fork () with
  | 0 -> (
      try
        ignore (Unix.setsid ());
        let devnull = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0o644 in
        let log_fd = Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644 in
        Unix.dup2 devnull Unix.stdin; Unix.dup2 log_fd Unix.stdout; Unix.dup2 log_fd Unix.stderr;
        if devnull <> Unix.stdin then Unix.close devnull;
        if log_fd <> Unix.stdout && log_fd <> Unix.stderr then Unix.close log_fd;
        Unix.execv exe args
      with _ -> Unix._exit 127)
  | pid -> pid

let spawn_node ~dir ~lineage ~stream ~fault_api ~otel_endpoint ~auth_mode ~auth_secret
    ~auth_stream_grant ~peers (n : node) =
  let exe = find_bin "recollectd.exe" in
  let ndir = Filename.concat dir (Printf.sprintf "node-%d" n.id) in
  mkdir_p ndir;
  let log_path = Filename.concat dir (Printf.sprintf "node-%d.log" n.id) in
  let peers_arg = String.concat "," (List.map (fun p -> Printf.sprintf "%d@%s:%d" p.id p.host p.raft_port) peers) in
  let args =
    [ exe; "--host"; n.host; "--port"; string_of_int n.http_port; "--dir"; ndir; "--stream"; stream;
      "--max-segment-bytes"; "4096"; "--raft-id"; string_of_int n.id; "--raft-port"; string_of_int n.raft_port;
      "--raft-lineage"; lineage; "--raft-peers"; peers_arg; "--raft-compact-after"; "32" ]
    @ (match n.admin with Some (ah, ap) -> [ "--admin-host"; ah; "--admin-port"; string_of_int ap ] | None -> [])
    @ (match auth_mode with Some m when m <> "" && m <> "off" -> [ "--auth-mode"; m ] | _ -> [])
    @ (match auth_secret with Some s when s <> "" -> [ "--auth-secret"; s ] | _ -> [])
    @ (match auth_stream_grant with Some g when g <> "" -> [ "--auth-stream-grant"; g ] | _ -> [])
    @ (if fault_api then [ "--raft-fault-api" ] else [])
    @ (match otel_endpoint with Some ep when String.trim ep <> "" -> [ "--otel-endpoint"; ep ] | _ -> [])
  in
  spawn_detached exe (Array.of_list args) log_path

let with_cluster_token c f =
  if !bearer_token <> None then f ()
  else
    match c.auth_mode with
    | Some ("dev-hs256" | "hs256") -> (
        let sec = match c.auth_secret with Some s when s <> "" -> Some s | _ -> Sys.getenv_opt "UF_SECRET" in
        match sec with
        | None -> f ()
        | Some secret ->
            let base = [ "recollect:read"; "recollect:write"; "recollect:verify"; "recollect:otel:read";
                         "recollect:admin:read"; "recollect:admin:operate"; "recollect:admin:faults" ] in
            let scopes = match c.auth_stream_grant with Some g when g <> "" -> g :: base | _ -> base in
            match Grant_jwt.sign_hs256 ~secret ~issuer:"uf-local" ~audience:"recollect"
                    ~subject:"recollect-raft-local" ~scopes ~ttl_s:300 () with
            | Error _ -> f ()
            | Ok tok ->
                let prev = !bearer_token in bearer_token := Some tok;
                Fun.protect ~finally:(fun () -> bearer_token := prev) f)
    | _ -> f ()

let is_node_ready n =
  match http_req ~timeout:1.0 n ~meth:"GET" ~path:"/ready" () with Ok (200, _) -> true | _ -> false

let wait_cluster_ready ?(timeout_s = 15.0) nodes =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if List.for_all is_node_ready nodes && find_leader nodes <> None then ()
    else if Unix.gettimeofday () >= deadline then fail "timed out waiting for local Raft cluster leader election and /ready"
    else (Unix.sleepf 0.1; loop ())
  in loop ()

let wait_node_ready ?(timeout_s = 15.0) ~peers target =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if is_node_ready target && find_leader peers <> None then ()
    else if Unix.gettimeofday () >= deadline then
      fail (Printf.sprintf "timed out waiting for restarted node %d /ready and cluster leader" target.id)
    else (Unix.sleepf 0.1; loop ())
  in loop ()

let pid_alive pid =
  if pid <= 0 then false
  else match Unix.kill pid 0 with
    | () -> true | exception Unix.Unix_error (Unix.EPERM, _, _) -> true | exception Unix.Unix_error _ -> false

let stop_pid sig_ pid = if pid > 0 then try Unix.kill pid sig_ with Unix.Unix_error _ -> ()

let local_down ~dir ~clean =
  if Sys.file_exists (state_path dir) then (
    let c = load_cluster ~dir in
    let live = List.filter (fun (_, pid) -> pid_alive pid) c.nodes in
    List.iter (fun (_, pid) -> stop_pid Sys.sigterm pid) live;
    if live <> [] then (
      Unix.sleepf 0.25;
      List.iter (fun (_, pid) -> if pid_alive pid then stop_pid Sys.sigkill pid) live);
    Printf.printf "Stopped %d local recollectd processes (%s)\n%!" (List.length live) dir);
  if clean then (rm_rf dir; Printf.printf "Removed %s\n%!" dir)

let local_up ~dir ~count ~base_port ~raft_base ~admin_base_port ~auth_mode ~auth_secret
    ~auth_stream_grant ~fault_api ~otel_endpoint ~stream ~lineage =
  if count < 1 || count > 9 then fail "--nodes must be between 1 and 9";
  let auth_mode =
    match Option.map (fun s -> String.lowercase_ascii (String.trim s)) auth_mode with
    | None | Some "" | Some "off" -> None
    | Some ("dev-hs256" | "hs256") -> Some "dev-hs256"
    | Some other -> fail ("unsupported --auth-mode (use off or dev-hs256): " ^ other)
  in
  let auth_secret =
    match auth_mode with
    | None -> None
    | Some _ -> (
        let sec = match auth_secret with Some s when s <> "" -> Some s | _ -> Sys.getenv_opt "UF_SECRET" in
        match sec with
        | Some s when String.length s >= 32 -> Some s
        | _ -> fail "--auth-mode dev-hs256 requires --auth-secret or UF_SECRET (>= 32 bytes)")
  in
  if Sys.file_exists (state_path dir) then local_down ~dir ~clean:false;
  mkdir_p dir;
  let nodes =
    List.init count (fun i ->
        let admin = Option.map (fun ab -> ("127.0.0.1", ab + i)) admin_base_port in
        { id = i + 1; host = "127.0.0.1"; http_port = base_port + i; admin; raft_port = raft_base + i })
  in
  let spawned =
    List.map (fun n -> (n, spawn_node ~dir ~lineage ~stream ~fault_api ~otel_endpoint
                             ~auth_mode ~auth_secret ~auth_stream_grant ~peers:nodes n)) nodes
  in
  let c = { dir; lineage; stream; fault_api; otel_endpoint; auth_mode; auth_secret;
            auth_stream_grant; admin_base_port; nodes = spawned } in
  save_cluster c;
  with_cluster_token c (fun () ->
    wait_cluster_ready nodes;
    print_status_table ~label:(Printf.sprintf "Local Raft Cluster (%s)" dir) nodes);
  Printf.printf "\nNext commands:\n";
  if auth_mode <> None then
    Printf.printf "  Mint token : export RECOLLECT_TOKEN=$(dune exec bin/recollect_raft.exe -- token --sub dev --grants \"recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read recollect:admin:operate\")\n";
  Printf.printf "  Watch live : dune exec bin/recollect_raft.exe -- watch --dir %s\n" dir;
  Printf.printf "  Run tests  : dune exec bin/recollect_raft.exe -- local test --dir %s --suite %s\n"
    dir (if fault_api then "all" else "smoke");
  Printf.printf "  Stop clean : dune exec bin/recollect_raft.exe -- local down --dir %s --clean\n%!" dir

let local_kill ~dir ~node_id =
  let c = load_cluster ~dir in
  match List.find_opt (fun (n, _) -> n.id = node_id) c.nodes with
  | None -> fail (Printf.sprintf "node %d not found in %s" node_id dir)
  | Some (_, pid) -> stop_pid Sys.sigkill pid; Printf.printf "Sent SIGKILL to local node %d (pid %d)\n%!" node_id pid

let wait_pid_exit ~timeout_s pid =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if not (pid_alive pid) then ()
    else if Unix.gettimeofday () >= deadline then (stop_pid Sys.sigkill pid; Unix.sleepf 0.1)
    else (Unix.sleepf 0.05; loop ())
  in
  loop ()

let local_restart ~dir ~node_id =
  let c = load_cluster ~dir in
  let peers = List.map fst c.nodes and restarted = ref None in
  let next_nodes =
    List.map
      (fun (n, pid) ->
        if n.id <> node_id then (n, pid)
        else (
          restarted := Some n; stop_pid Sys.sigterm pid; wait_pid_exit ~timeout_s:3.0 pid;
          let new_pid =
            spawn_node ~dir:c.dir ~lineage:c.lineage ~stream:c.stream ~fault_api:c.fault_api
              ~otel_endpoint:c.otel_endpoint ~auth_mode:c.auth_mode ~auth_secret:c.auth_secret
              ~auth_stream_grant:c.auth_stream_grant ~peers n
          in
          Printf.printf "Restarted local node %d (pid %d)\n%!" node_id new_pid; (n, new_pid)))
      c.nodes
  in
  match !restarted with
  | None -> fail (Printf.sprintf "node %d not found in %s" node_id dir)
  | Some target ->
      let c2 = { c with nodes = next_nodes } in
      save_cluster c2;
      with_cluster_token c2 (fun () -> wait_node_ready ~peers target)

let local_logs ~dir ~node_id ~lines =
  let p = Filename.concat dir (Printf.sprintf "node-%d.log" node_id) in
  if not (Sys.file_exists p) then fail ("log file not found: " ^ p);
  let all = In_channel.with_open_text p In_channel.input_all |> String.split_on_char '\n' in
  let drop = max 0 (List.length all - lines) in
  List.iteri (fun i line -> if i >= drop && line <> "" then print_endline line) all
