(* Regression tests for onboarding & chaos fixes:
   1. Detached daemon survival across subshell exit + local restart with down peer
      + live PID accounting in local down + zero uncaught thread exceptions on idle
   2. Local cluster with --auth-mode dev-hs256, --admin-base-port, UF_RECOLLECT_TOKEN, --admin-nodes
   3. HTTP reject_busy >4KB POST 503 (no ECONNRESET), non-blocking accept loop under idle burst,
      431 clean drain, duplicate Content-Length 400, Transfer-Encoding+Content-Length 400 *)

open Recollect
open Http_json

let fail msg = Printf.eprintf "FAIL: %s\n%!" msg; exit 1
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

let free_port_block n =
  let rec try_base b tries =
    if tries <= 0 then fail "no free port block"
    else
      let ok = List.init n (fun i ->
        let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
          try Unix.setsockopt fd Unix.SO_REUSEADDR true;
              Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, b + i)); true
          with Unix.Unix_error _ -> false)) |> List.for_all Fun.id in
      if ok then b else try_base (b + n + 7) (tries - 1)
  in
  try_base (22000 + Random.int 10000) 80

let find_bin name =
  List.find Sys.file_exists [ "../bin/" ^ name; "_build/default/bin/" ^ name; "./bin/" ^ name ]

let run_capture cmd =
  let ic = Unix.open_process_in (cmd ^ " 2>&1") in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with
  | Unix.WEXITED code -> (code, out)
  | _ -> (1, out)

let contains hay needle =
  let hl = String.length hay and nl = String.length needle in
  let rec f i = if i + nl > hl then false else if String.sub hay i nl = needle then true else f (i + 1) in
  nl = 0 || f 0

let raw_http ~port ?(timeout = 3.0) raw_req =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with _ -> ()) (fun () ->
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let rec send off =
      if off < String.length raw_req then
        let k = Unix.write_substring fd raw_req off (String.length raw_req - off) in
        send (off + k)
    in
    send 0;
    let buf = Buffer.create 256 and tmp = Bytes.create 4096 in
    let rec recv () =
      match Unix.read fd tmp 0 4096 with
      | 0 -> ()
      | k -> Buffer.add_subbytes buf tmp 0 k; recv ()
    in
    recv ();
    let raw = Buffer.contents buf in
    let line = List.hd (String.split_on_char '\r' raw) in
    match String.split_on_char ' ' line with
    | _ :: c :: _ -> (int_of_string c, raw)
    | _ -> fail ("bad HTTP response: " ^ raw))

let pid_alive pid =
  match Unix.kill pid 0 with
  | () -> true | exception Unix.Unix_error (Unix.EPERM, _, _) -> true | exception Unix.Unix_error _ -> false

(* 1. Detached daemon survival, idle zero uncaught errors, restart with down peer, live PID down count *)
let test_detached_local_up_restart_and_idle_logs () =
  let ctl = find_bin "recollect_raft.exe" in
  let dir = mk_tmp "ufs-detach-cli" in
  let bp = free_port_block 3 and rp = free_port_block 3 in
  Fun.protect ~finally:(fun () ->
    ignore (run_capture (Printf.sprintf "%s local down --dir %s --clean" (Filename.quote ctl) (Filename.quote dir)));
    rm_rf dir) (fun () ->
    (* Spawn inside a subshell that exits immediately after local up returns *)
    let rc, out = run_capture (Printf.sprintf "sh -c '%s local up --nodes 3 --dir %s --base-port %d --raft-port %d'"
      ctl dir bp rp) in
    check ("subshell local up failed: " ^ out) (rc = 0);
    (* Wait 1.6s to exceed the old 1.0s SO_RCVTIMEO and prove detached daemons stay alive cleanly *)
    Unix.sleepf 1.6;
    let cj = In_channel.with_open_text (Filename.concat dir "cluster.json") In_channel.input_all in
    let pids = match Json_parser.parse cj with
      | Ok (JObject fs) -> (match List.assoc_opt "nodes" fs with
          | Some (JArray ns) -> List.filter_map (function JObject nfs ->
              (match List.assoc_opt "pid" nfs with Some (JInt p) -> Some (Int64.to_int p) | _ -> None) | _ -> None) ns
          | _ -> [])
      | _ -> []
    in
    check "cluster.json recorded 3 PIDs" (List.length pids = 3);
    check "all 3 detached recollectd PIDs survived subshell exit" (List.for_all pid_alive pids);
    for id = 1 to 3 do
      let log = In_channel.with_open_text (Filename.concat dir (Printf.sprintf "node-%d.log" id)) In_channel.input_all in
      check (Printf.sprintf "node-%d.log has uncaught thread exception: %s" id log)
        (not (contains log "uncaught exception") && not (contains log "killed on"))
    done;
    (* Kill node 2 (leave it down!), then restart node 3: local restart MUST NOT block on stopped node 2 *)
    let rc_k, out_k = run_capture (Printf.sprintf "%s local kill 2 --dir %s" ctl dir) in
    check ("local kill 2 failed: " ^ out_k) (rc_k = 0);
    Unix.sleepf 0.2;
    let rc_r, out_r = run_capture (Printf.sprintf "%s local restart 3 --dir %s" ctl dir) in
    check ("local restart 3 with down node 2 failed: " ^ out_r) (rc_r = 0);
    (* local down must count only the 2 live processes, not dead node 2 *)
    let rc_d, out_d = run_capture (Printf.sprintf "%s local down --dir %s" ctl dir) in
    check ("local down failed: " ^ out_d) (rc_d = 0);
    check ("expected 'Stopped 2 local recollectd processes', got: " ^ out_d)
      (contains out_d "Stopped 2 local recollectd processes");
    Printf.printf "  [PASS] Detached local up survived subshell, 0 thread errors on idle, restart worked with down peer, live PID count=2\n%!")

(* 2. local up --auth-mode --admin-base-port + UF_RECOLLECT_TOKEN + --admin-nodes *)
let test_local_auth_and_admin_port_cli () =
  let ctl = find_bin "recollect_raft.exe" in
  let dir = mk_tmp "ufs-auth-cli" in
  let bp = free_port_block 3 and ap = free_port_block 3 and rp = free_port_block 3 in
  let secret = "0123456789abcdef0123456789abcdef-cli-auth-secret" in
  Fun.protect ~finally:(fun () ->
    ignore (run_capture (Printf.sprintf "%s local down --dir %s --clean" (Filename.quote ctl) (Filename.quote dir)));
    rm_rf dir) (fun () ->
    let rc_up, out_up = run_capture (Printf.sprintf
      "%s local up --nodes 3 --dir %s --base-port %d --raft-port %d --admin-base-port %d --auth-mode dev-hs256 --auth-secret %s --auth-stream-grant recollect:stream:uf.events"
      ctl dir bp rp ap secret) in
    check ("auth local up failed: " ^ out_up) (rc_up = 0);
    let rc_tok, out_tok = run_capture (Printf.sprintf
      "%s token --sub ops --secret %s --grants 'recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read recollect:stream:uf.events'"
      ctl secret) in
    check ("token mint failed: " ^ out_tok) (rc_tok = 0);
    let tok = String.trim out_tok in
    let env_pfx = Printf.sprintf "UF_RECOLLECT_TOKEN=%s " (Filename.quote tok) in
    let rc_st, out_st = run_capture (env_pfx ^ Printf.sprintf "%s status --dir %s" ctl dir) in
    check ("status with UF_RECOLLECT_TOKEN failed: " ^ out_st) (rc_st = 0 && contains out_st "3/3 ready");
    let rc_w, out_w = run_capture (env_pfx ^ Printf.sprintf "%s write --dir %s --key cli-k --payload cli-v" ctl dir) in
    check ("write with auth+admin-port failed: " ^ out_w) (rc_w = 0 && contains out_w "HTTP 200");
    let rc_r, out_r = run_capture (env_pfx ^ Printf.sprintf "%s read --dir %s --key cli-k" ctl dir) in
    check ("read with auth+admin-port failed: " ^ out_r) (rc_r = 0 && contains out_r "cli-v");
    let rc_v, out_v = run_capture (env_pfx ^ Printf.sprintf "%s verify --dir %s" ctl dir) in
    check ("verify with auth+admin-port failed: " ^ out_v) (rc_v = 0 && contains out_v "PASS:");
    let nodes_csv = Printf.sprintf "1@127.0.0.1:%d,2@127.0.0.1:%d,3@127.0.0.1:%d" bp (bp+1) (bp+2) in
    let admin_csv = Printf.sprintf "1@127.0.0.1:%d,2@127.0.0.1:%d,3@127.0.0.1:%d" ap (ap+1) (ap+2) in
    let rc_an, out_an = run_capture (env_pfx ^ Printf.sprintf "%s status --nodes %s --admin-nodes %s" ctl nodes_csv admin_csv) in
    check ("--admin-nodes status failed: " ^ out_an) (rc_an = 0 && contains out_an "3/3 ready");
    Printf.printf "  [PASS] local up --auth-mode --admin-base-port, UF_RECOLLECT_TOKEN & --admin-nodes verified\n%!")

(* 3. HTTP reject_busy >4KB POST 503 + non-blocking idle burst + 431 drain + Content-Length smuggling 400 *)
let test_http_backpressure_and_hygiene () =
  let dir = mk_tmp "ufs-http-hygiene" in
  let port = free_port () in
  let stop = ref false in
  Fun.protect ~finally:(fun () -> stop := true; Unix.sleepf 0.1; rm_rf dir) (fun () ->
    let st = Result.get_ok (Disk_store.open_store ~dir ~stream:"s" ()) in
    let ready = ref false in
    let th = Thread.create (fun () ->
      Http_server.serve ~stop ~on_ready:(fun _ -> ready := true)
        ~backend:(Http_types.local_backend st) ~max_connections:1 ~port st) () in
    Fun.protect ~finally:(fun () -> stop := true; (try Thread.join th with _ -> ()); Disk_store.close st) (fun () ->
      let rec wait () = if not !ready then (Unix.sleepf 0.02; wait ()) in wait ();
      (* Duplicate differing Content-Length -> 400 *)
      let c_dup, _ = raw_http ~port
        "POST /v1/append HTTP/1.1\r\nHost: localhost\r\nContent-Length: 5\r\nContent-Length: 10\r\nConnection: close\r\n\r\nhello" in
      check (Printf.sprintf "duplicate differing Content-Length want 400, got %d" c_dup) (c_dup = 400);
      (* Transfer-Encoding + Content-Length -> 400 *)
      let c_te, _ = raw_http ~port
        "POST /v1/append HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello" in
      check (Printf.sprintf "TE + CL want 400, got %d" c_te) (c_te = 400);
      (* Oversized headers (>64KB) -> clean 431 (not ECONNRESET) *)
      let big_hdr = "GET /health HTTP/1.1\r\nHost: localhost\r\nX-Pad: " ^ String.make 80000 'a' ^ "\r\n\r\n" in
      let c_431, _ = raw_http ~port big_hdr in
      check (Printf.sprintf "oversized headers want 431, got %d" c_431) (c_431 = 431);
      (* Saturate max_connections=1 with a slow socket, then test >4KB POST 503 AND idle burst speed *)
      let hold = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.connect hold (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      ignore (Unix.write_substring hold "GET /health HTTP/1.1\r\n" 0 22);
      Fun.protect ~finally:(fun () -> try Unix.close hold with _ -> ()) (fun () ->
        Unix.sleepf 0.05;
        let big_body = String.make 32768 'x' in
        let big_post = Printf.sprintf
          "POST /v1/append HTTP/1.1\r\nHost: localhost\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
          (String.length big_body) big_body in
        let c_503, _ = raw_http ~port big_post in
        check (Printf.sprintf "32KB POST during busy want clean 503 (no ECONNRESET), got %d" c_503) (c_503 = 503);
        (* Open 12 idle connections during busy: offloaded reject_busy must NOT stall accept loop (12*50ms = 600ms) *)
        let t0 = Unix.gettimeofday () in
        let fds = List.init 12 (fun _ ->
          let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
          Unix.setsockopt_float fd Unix.SO_RCVTIMEO 1.5;
          Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port)); fd) in
        let accept_elapsed = Unix.gettimeofday () -. t0 in
        List.iter (fun fd ->
          let b = Bytes.create 256 in
          let n = try Unix.read fd b 0 256 with _ -> 0 in
          let s = Bytes.sub_string b 0 n in
          (try Unix.close fd with _ -> ());
          check ("idle rejected socket should get 503, got: " ^ s) (contains s "503 Service Unavailable")) fds;
        check (Printf.sprintf "accept loop stalled %.3fs on 12 idle rejects (must be <0.4s)" accept_elapsed)
          (accept_elapsed < 0.4));
      Printf.printf "  [PASS] HTTP backpressure (32KB POST -> 503, non-blocking idle burst), 431 drain & RFC 9112 CL/TE 400 verified\n%!"))

let () =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Printf.printf "=== Recollect Chaos & Onboarding CLI Regression Suite ===\n%!";
  test_http_backpressure_and_hygiene ();
  test_detached_local_up_restart_and_idle_logs ();
  test_local_auth_and_admin_port_cli ();
  Printf.printf "ALL CHAOS & CLI REGRESSION TESTS PASSED.\n%!"
