open Recollect

let check b msg = if not b then failwith msg

let contains s term =
  let rec loop i =
    i + String.length term <= String.length s
    && (String.sub s i (String.length term) = term || loop (i + 1))
  in
  loop 0

let ok = function
  | Ok x -> x
  | Error e -> failwith (Net_peer.string_of_peer_error e)

let children = ref []

let temp () =
  let p = Filename.temp_file "cluster-mode" "" in
  Sys.remove p;
  Unix.mkdir p 0o700;
  p

let free_port () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let p =
    match Unix.getsockname s with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  Unix.close s;
  p

let start_peer id dir port =
  match Unix.fork () with
  | 0 ->
      ignore (Net_peer.serve ~peer_id:id ~dir ~port ());
      exit 0
  | pid ->
      children := pid :: !children;
      pid

let stop pid =
  Unix.kill pid Sys.sigkill;
  ignore (Unix.waitpid [] pid);
  children := List.filter (( <> ) pid) !children

let wait f =
  let rec loop n =
    if n = 0 then failwith "startup timeout"
    else if f () then ()
    else (
      Unix.sleepf 0.05;
      loop (n - 1))
  in
  loop 200

let request port path body =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt_float fd Unix.SO_RCVTIMEO 5.;
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      let meth = if body = "" then "GET" else "POST" in
      let raw =
        Printf.sprintf
          "%s %s HTTP/1.1\r\n\
           Host: localhost\r\n\
           Content-Type: application/json\r\n\
           Content-Length: %d\r\n\
           Connection: close\r\n\
           \r\n\
           %s"
          meth path (String.length body) body
      in
      Disk_io.write_all fd (Bytes.of_string raw) 0 (String.length raw);
      let buf = Bytes.create 4096 and out = Buffer.create 4096 in
      let rec read () =
        match Unix.read fd buf 0 4096 with
        | 0 -> Buffer.contents out
        | n ->
            Buffer.add_subbytes out buf 0 n;
            read ()
      in
      read ())

let daemon peers dir port =
  let bin = "../bin/recollectd.exe" in
  let args =
    [|
      bin;
      "--dir";
      dir;
      "--port";
      string_of_int port;
      "--peers";
      peers;
      "--quorum";
      "2";
      "--epoch";
      "1";
    |]
  in
  let null =
    Unix.openfile
      (Filename.concat dir "daemon.log")
      [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_APPEND ]
      0o600
  in
  let pid = Unix.create_process bin args null null null in
  Unix.close null;
  children := pid :: !children;
  wait (fun () ->
      try contains (request port "/health" "") "200 OK" with _ -> false);
  pid

let () =
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun pid ->
          (try Unix.kill pid Sys.sigkill with _ -> ());
          ignore (Unix.waitpid [] pid))
        !children)
    (fun () ->
      let dirs = List.init 3 (fun _ -> temp ())
      and ports = List.init 3 (fun _ -> free_port ()) in
      let peers =
        List.mapi
          (fun i port ->
            {
              Net_peer.peer_id = "p" ^ string_of_int i;
              host = "127.0.0.1";
              port;
            })
          ports
      in
      let pids =
        List.map2
          (fun (p : Net_peer.peer_addr) dir ->
            start_peer p.Net_peer.peer_id dir p.port)
          peers dirs
      in
      List.iter
        (fun (p : Net_peer.peer_addr) ->
          wait (fun () ->
              Result.is_ok
                (Net_peer.Client.ping ~host:p.Net_peer.host ~port:p.port ())))
        peers;
      let spec =
        String.concat ","
          (List.map
             (fun (p : Net_peer.peer_addr) ->
               Printf.sprintf "%s@%s:%d" p.Net_peer.peer_id p.host p.port)
             peers)
      in
      let journal = temp () and port = free_port () in
      let server = daemon spec journal port in
      let one =
        {|{"request_id":"one","schema":"test.record@1","author":"test","entity_type":"sensor","key":"t","payload":"42","commit_ts_ms":1,"valid_from_ms":1}|}
      in
      check
        (contains (request port "/v1/append" one) "200 OK")
        "initial HTTP quorum append";
      stop (List.nth pids 2);
      let two =
        {|{"request_id":"two","schema":"test.record@1","author":"test","entity_type":"sensor","key":"t","payload":"96","commit_ts_ms":2,"valid_from_ms":2}|}
      in
      check
        (contains (request port "/v1/append" two) "200 OK")
        "HTTP append with peer killed";
      check
        (contains (request port "/v1/entity?type=sensor&key=t" "") "96")
        "entity";
      check
        (contains
           (request port "/v1/reconstruct?known_at=1&valid_at=1" "")
           "42")
        "historical reconstruction";
      stop server;
      ignore (start_peer "p2" (List.nth dirs 2) (List.nth ports 2));
      wait (fun () ->
          Result.is_ok
            (Net_peer.Client.ping ~host:"127.0.0.1" ~port:(List.nth ports 2) ()));
      let server2 = daemon spec journal port in
      check
        (contains (request port "/v1/append" two) "\"deduplicated\":true")
        "restart retry";
      check
        (contains (request port "/v1/verify" "") "\"ok\":true")
        "verify quorum";
      let copies =
        List.map
          (fun (p : Net_peer.peer_addr) ->
            ok
              (Net_peer.Client.fetch_committed ~host:p.Net_peer.host
                 ~port:p.port ~up_to_lsn:2L ()))
          peers
      in
      check
        (List.for_all
           (fun r ->
             r.Net_peer.up_to_lsn = 2L
             && r.digest_hex = (List.hd copies).digest_hex)
           copies)
        "repair parity";
      stop (List.nth pids 0);
      stop (List.nth pids 1);
      let three =
        {|{"request_id":"three","schema":"test.record@1","author":"test","entity_type":"sensor","key":"t","payload":"100","commit_ts_ms":3,"valid_from_ms":3}|}
      in
      check
        (contains (request port "/v1/append" three) "503 Service Unavailable")
        "lost quorum unresolved";
      check
        (contains (request port "/v1/entity?type=sensor&key=t" "") "96")
        "unresolved hidden";
      check
        (contains (request port "/v1/append" one) "503 Service Unavailable")
        "unrelated request blocked";
      stop server2;
      ignore (start_peer "p0" (List.nth dirs 0) (List.nth ports 0));
      ignore (start_peer "p1" (List.nth dirs 1) (List.nth ports 1));
      List.iter
        (fun (p : Net_peer.peer_addr) ->
          wait (fun () ->
              Result.is_ok (Net_peer.Client.ping ~host:p.host ~port:p.port ())))
        peers;
      let server3 = daemon spec journal port in
      check
        (contains (request port "/v1/append" three) "\"deduplicated\":true")
        "pending intent resolved across restart";
      stop server3;
      (match
         Cluster_client.open_client ~dir:journal ~stream:"uf.events" ~peers
           ~qa:3 ~epoch:1L ()
       with
      | Error _ -> ()
      | Ok c ->
          Cluster_client.close c;
          failwith "changed ensemble accepted");
      let manifest = Filename.concat journal "coordinator.rcl" in
      let fd = Unix.openfile manifest [ Unix.O_WRONLY ] 0 in
      ignore (Unix.write fd (Bytes.of_string "BAD!") 0 4);
      Unix.close fd;
      (match
         Cluster_client.open_client ~dir:journal ~stream:"uf.events" ~peers
           ~qa:2 ~epoch:1L ()
       with
      | Error _ -> ()
      | Ok c ->
          Cluster_client.close c;
          failwith "corrupt authority accepted");
      let preserved = In_channel.with_open_bin manifest In_channel.input_all in
      check (String.sub preserved 0 4 = "BAD!") "corrupt authority overwritten";
      Sys.remove manifest;
      (match
         Cluster_client.open_client ~dir:journal ~stream:"uf.events" ~peers
           ~qa:2 ~epoch:1L ()
       with
      | Error _ -> ()
      | Ok c ->
          Cluster_client.close c;
          failwith "missing authority adopted journal");
      check (not (Sys.file_exists manifest)) "missing authority recreated";
      print_endline
        "PASS: HTTP quorum, SIGKILL peer, restart retry, temporal reads and \
         3-peer repair")
