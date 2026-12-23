(* Integration tests for recollectd --endpoint-file, --lifeline, and
   --idle-shutdown-ms grace timer, plus stale-socket recovery & PID guard. *)

open Recollect
open Http_json

let fail msg = failwith ("FAIL: " ^ msg)
let check msg cond = if not cond then fail msg

let mk_short_tmp prefix =
  let p = Printf.sprintf "/tmp/%s-%d-%05x" prefix (Unix.getpid ()) (Random.int 0xfffff) in
  Unix.mkdir p 0o755; p

let rec rm_rf p =
  if try ignore (Unix.lstat p); true with Unix.Unix_error _ -> false then
    let st = Unix.lstat p in
    if st.Unix.st_kind = Unix.S_DIR then (
      Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p);
      Unix.rmdir p)
    else Unix.unlink p

let find_recollectd () =
  List.find Sys.file_exists
    [ "../bin/recollectd.exe"; "_build/default/bin/recollectd.exe"; "./bin/recollectd.exe" ]

let http_get ~port ~path =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO 2.0;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO 2.0;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let req = Printf.sprintf "GET %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n" path port in
    let rec send off =
      if off < String.length req then send (off + Unix.write_substring fd req off (String.length req - off))
    in
    send 0;
    let buf = Buffer.create 256 and tmp = Bytes.create 1024 in
    let rec recv () =
      match Unix.read fd tmp 0 1024 with
      | 0 -> ()
      | n -> Buffer.add_subbytes buf tmp 0 n; recv ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv ()
    in
    recv ();
    let raw = Buffer.contents buf in
    let line = List.hd (String.split_on_char '\r' raw) in
    int_of_string (List.nth (String.split_on_char ' ' line) 1))

let connect_unix path =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  (try Unix.connect fd (Unix.ADDR_UNIX path)
   with exn -> (try Unix.close fd with _ -> ()); raise exn);
  fd

let is_alive pid =
  match Unix.waitpid [ Unix.WNOHANG ] pid with
  | 0, _ -> true
  | _ -> false

let wait_file path timeout_s =
  let dl = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if Sys.file_exists path then ()
    else if Unix.gettimeofday () >= dl then fail ("timed out waiting for " ^ path)
    else (Thread.delay 0.02; loop ())
  in
  loop ()

let wait_exit pid timeout_s =
  let dl = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | p, st when p = pid -> st
    | _ when Unix.gettimeofday () >= dl -> fail "timed out waiting for process exit"
    | _ -> Thread.delay 0.02; loop ()
  in
  loop ()

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> fail ("missing string " ^ k)
let jint k j = match jfield k j with Some (JInt n) -> Int64.to_int n | _ -> fail ("missing int " ^ k)

let test_stale_socket_and_pid_guard () =
  let dir = mk_short_tmp "ufs-ll-unit" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    (* Create a stale Unix socket (bound then closed without unlink) *)
    let sock_path = Filename.concat dir "stale.sock" in
    let sfd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.bind sfd (Unix.ADDR_UNIX sock_path);
    Unix.close sfd;
    let fired = Atomic.make false in
    let ll = Lifeline.start ~path:sock_path ~idle_shutdown_ms:5000 ~on_idle:(fun () -> Atomic.set fired true) () in
    Lifeline.stop ll;
    check "stale socket cleaned and unlinked on stop" (not (Sys.file_exists sock_path));
    (* PID-guarded endpoint cleanup does not remove file overwritten by another PID *)
    let ep_path = Filename.concat dir "ep.json" in
    let cleanup = Lifeline.write_endpoint ~path:ep_path ~host:"127.0.0.1" ~port:1234 ~stream:"s" ~lineage:"l" () in
    Out_channel.with_open_bin ep_path (fun oc -> output_string oc {|{"pid":99999999}|});
    cleanup ();
    check "cleanup preserves endpoint owned by another pid" (Sys.file_exists ep_path);
    Printf.printf "  [PASS] Stale socket recovery & PID-guarded endpoint cleanup\n%!")

let test_recollectd_lifeline_and_endpoint () =
  let dir = mk_short_tmp "ufs-ll" in
  let data_dir = Filename.concat dir "data" in
  let ep_file = Filename.concat dir "endpoint.json" in
  let ll_path = Filename.concat dir "lifeline" in
  let log_path = Filename.concat dir "recollectd.log" in
  let secret = String.make 64 'a' in
  let exe = find_recollectd () in
  let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
  let log = Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  let args =
    [|
      exe; "--host"; "127.0.0.1"; "--port"; "0"; "--dir"; data_dir; "--stream"; "ll.test";
      "--endpoint-file"; ep_file; "--lifeline"; ll_path; "--idle-shutdown-ms"; "400";
      "--max-retry-entries"; "0"; "--auth-mode"; "dev-hs256"; "--auth-secret"; secret;
    |]
  in
  let pid = Unix.create_process exe args dn log log in
  Unix.close dn; Unix.close log;
  let open_clients = ref [] in
  let close_client fd =
    open_clients := List.filter (fun x -> x <> fd) !open_clients;
    try Unix.close fd with Unix.Unix_error _ -> ()
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun fd -> try Unix.close fd with _ -> ()) !open_clients;
      (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
      (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ());
      rm_rf dir)
    (fun () ->
      wait_file ep_file 5.0;
      (* Connect two lifeline clients immediately before initial 400ms idle elapses *)
      let c1 = connect_unix ll_path in
      open_clients := c1 :: !open_clients;
      let c2 = connect_unix ll_path in
      open_clients := c2 :: !open_clients;

      let raw = In_channel.with_open_bin ep_file In_channel.input_all in
      let j = match Json_parser.parse raw with Ok j -> j | Error e -> fail ("endpoint json: " ^ e) in
      let port = jint "port" j in
      check "endpoint port > 0" (port > 0);
      check "endpoint host" (jstr "host" j = "127.0.0.1");
      check "endpoint url" (jstr "url" j = Printf.sprintf "http://127.0.0.1:%d" port);
      check "endpoint stream" (jstr "stream" j = "ll.test");
      check "endpoint lineage non-empty" (jstr "lineage" j <> "");
      check "endpoint pid matches" (jint "pid" j = pid);
      check "/health responds 200" (http_get ~port ~path:"/health" = 200);

      (* Two clients connected: wait 600ms -> stays alive *)
      Thread.delay 0.6;
      check "server alive with 2 clients" (is_alive pid && http_get ~port ~path:"/health" = 200);

      (* Close client 1 -> wait 600ms -> stays alive while client 2 holds lifeline *)
      close_client c1;
      Thread.delay 0.6;
      check "server alive with client 2 only" (is_alive pid && http_get ~port ~path:"/health" = 200);

      (* Close client 2 -> wait 150ms -> connect client 3 before 400ms grace -> wait 600ms -> alive! *)
      close_client c2;
      Thread.delay 0.15;
      let c3 = connect_unix ll_path in
      open_clients := c3 :: !open_clients;
      Thread.delay 0.6;
      check "grace timer cancelled by client 3" (is_alive pid && http_get ~port ~path:"/health" = 200);

      (* Close client 3 -> wait up to 2s -> exits cleanly with status 0 and removes files *)
      close_client c3;
      let st = wait_exit pid 2.0 in
      check "recollectd exited cleanly with status 0" (st = Unix.WEXITED 0);
      check "endpoint.json removed on clean exit" (not (Sys.file_exists ep_file));
      check "lifeline socket removed on clean exit"
        (try ignore (Unix.lstat ll_path); false with Unix.Unix_error (Unix.ENOENT, _, _) -> true);
      Printf.printf "  [PASS] recollectd --endpoint-file & --lifeline multi-client + grace + clean exit\n%!")

let () =
  Random.self_init ();
  Printf.printf "=== Lifeline & Endpoint Discovery Suite ===\n%!";
  test_stale_socket_and_pid_guard ();
  test_recollectd_lifeline_and_endpoint ();
  Printf.printf "ALL LIFELINE TESTS PASSED.\n%!"
