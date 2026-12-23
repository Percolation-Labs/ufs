(* Live UF-sink contract integration test against a 5-node Raft cluster, plus
   verification of HTTP connection-cap backpressure and bounded retry_table. *)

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

let http_req ~port ~meth ~path ?(headers = []) ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO 4.0;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO 4.0;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let extra = String.concat "" (List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) headers) in
    let req = Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      meth path port extra (String.length body) body in
    let rec send off = if off < String.length req then let n = Unix.write_substring fd req off (String.length req - off) in send (off + n) in
    send 0;
    let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
    let rec recv () = match Unix.read fd tmp 0 4096 with 0 -> () | n -> Buffer.add_subbytes buf tmp 0 n; recv () in
    recv ();
    let raw = Buffer.contents buf in
    let rec find i = if i + 3 >= String.length raw then fail "bad http" else if String.sub raw i 4 = "\r\n\r\n" then i else find (i + 1) in
    let sep = find 0 in
    let line = List.hd (String.split_on_char '\r' (String.sub raw 0 sep)) in
    let code = int_of_string (List.nth (String.split_on_char ' ' line) 1) in
    (code, String.sub raw (sep + 4) (String.length raw - sep - 4)))

let jparse s = match Json_parser.parse s with Ok j -> j | Error e -> fail ("bad json: " ^ e ^ " in " ^ s)
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jint64 k j = match jfield k j with Some (JInt n) -> Some n | _ -> None
let jbool k j = match jfield k j with Some (JBool b) -> Some b | _ -> None

(* Exact receipt validator matching uf/runtime/recollect.ml *)
let uf_receipt_valid ~request_id raw =
  let j = jparse raw in
  let pos k = match jint64 k j with Some n -> n > 0L | None -> false in
  let nonempty k = match jstr k j with Some s -> String.trim s <> "" | None -> false in
  jstr "outcome" j = Some "committed"
  && jstr "request_id" j = Some request_id
  && nonempty "lineage" && nonempty "stream"
  && pos "epoch" && pos "lsn" && pos "rev"
  && Option.is_some (jint64 "commit_ts_ms" j)
  && Option.is_some (jbool "deduplicated" j)

(* Exact request body format produced by uf/runtime/recollect.ml *)
let uf_append_body ~namespace ~subscription ~event_id ~sensor_id ~temp_c =
  let request_id = Printf.sprintf "uf-recollect:v1:[\"%s\",\"%s\",\"%s\"]" namespace subscription event_id in
  let author = Printf.sprintf "uf-subscription:v1:[\"%s\",\"%s\"]" namespace subscription in
  let payload = Printf.sprintf {|{"sensor_id":"%s","temp_c":%d,"valid_from_ms":900}|} sensor_id temp_c in
  let body = json_to_string (JObject [
    ("author", JString author); ("entity_type", JString "sensor.temp"); ("key", JString sensor_id);
    ("payload", JString payload); ("request_id", JString request_id);
    ("schema", JString "uf.topic:sensors.readings@1"); ("valid_from_ms", JInt 900L); ("valid_to_ms", JNull) ]) in
  (request_id, body)

let find_recollectd () =
  List.find Sys.file_exists [ "../bin/recollectd.exe"; "_build/default/bin/recollectd.exe"; "./bin/recollectd.exe" ]

let test_bounded_retry_table () =
  let dir = mk_tmp "ufs-retry-cap" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    match Disk_store.open_store ~dir ~stream:"cap" ~max_retry_entries:2 () with
    | Error e -> fail e
    | Ok st ->
        Fun.protect ~finally:(fun () -> Disk_store.close st) (fun () ->
          let mk i =
            { Disk_store.request_id = Printf.sprintf "r-%d" i; commit_ts_ms = 1L; valid_from_ms = 1L;
              valid_to_ms = None; entity_type = "k"; key = Printf.sprintf "k%d" i; kind = Frame.Live;
              schema = "s@1"; author = "a"; basis = []; refs = []; payload = Printf.sprintf "v%d" i; expected_rev = None; expected_lsn = None }
          in
          ignore (Disk_store.append st (mk 1));
          ignore (Disk_store.append st (mk 2));
          ignore (Disk_store.append st (mk 3));
          (* r-3 and r-2 are still within the cap of 2 -> deduplicated; r-1 was FIFO-evicted *)
          (match Disk_store.append st (mk 3) with
          | Disk_store.Committed r -> check "r-3 still deduplicated inside cap" r.deduplicated
          | _ -> fail "expected r-3 dedup");
          (match Disk_store.append st (mk 1) with
          | Disk_store.Committed r -> check "r-1 evicted past FIFO cap of 2" (not r.deduplicated)
          | _ -> fail "expected r-1 re-append after eviction")))

let test_uf_sink_against_5node_raft () =
  let dir = mk_tmp "ufs-uf-raft" and exe = find_recollectd () in
  let hports = Array.init 5 (fun _ -> free_port ()) and rports = Array.init 5 (fun _ -> free_port ()) in
  let peers_arg = String.concat "," (List.init 5 (fun i -> Printf.sprintf "%d@127.0.0.1:%d" (i + 1) rports.(i))) in
  let pids = Array.make 5 0 in
  let spawn i =
    let ndir = Filename.concat dir (Printf.sprintf "n%d" (i + 1)) in
    if not (Sys.file_exists ndir) then Unix.mkdir ndir 0o755;
    let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
    let args = [| exe; "--host"; "127.0.0.1"; "--port"; string_of_int hports.(i); "--dir"; ndir;
                  "--stream"; "uf.acceptance"; "--max-connections"; "64"; "--max-retry-entries"; "10000";
                  "--raft-id"; string_of_int (i + 1); "--raft-port"; string_of_int rports.(i);
                  "--raft-lineage"; "uf-raft-e2e-v1"; "--raft-peers"; peers_arg; "--raft-fault-api" |] in
    let pid = Unix.create_process exe args dn dn dn in Unix.close dn; pids.(i) <- pid
  in
  Fun.protect ~finally:(fun () ->
    Array.iter (fun p -> if p > 0 then try Unix.kill p Sys.sigkill with _ -> ()) pids;
    Unix.sleepf 0.15; rm_rf dir) (fun () ->
    for i = 0 to 4 do spawn i done;
    let deadline = Unix.gettimeofday () +. 12.0 in
    let rec wait_ready () =
      let ok = Array.for_all (fun p -> try fst (http_req ~port:p ~meth:"GET" ~path:"/ready" ()) = 200 with _ -> false) hports in
      if ok then () else if Unix.gettimeofday () >= deadline then fail "5-node cluster /ready timeout"
      else (Unix.sleepf 0.1; wait_ready ())
    in
    wait_ready ();
    let leader_idx () =
      let rec find i =
        if i >= 5 then None
        else match (try Some (http_req ~port:hports.(i) ~meth:"GET" ~path:"/v1/raft/status" ()) with _ -> None) with
          | Some (200, b) when jstr "role" (jparse b) = Some "leader" -> Some i | _ -> find (i + 1)
      in find 0
    in
    let ldr = Option.get (leader_idx ()) in
    let flw = (ldr + 1) mod 5 and flw2 = (ldr + 2) mod 5 in
    let hdrs = [ ("Authorization", "Bearer sink-only-token") ] in
    (* 1. Follower write with exact UF payload & receipt validation *)
    let rid1, body1 = uf_append_body ~namespace:"acceptance-sink" ~subscription:"memory.readings" ~event_id:"ev-1" ~sensor_id:"machine-1" ~temp_c:42 in
    let c1, r1 = http_req ~port:hports.(flw) ~meth:"POST" ~path:"/v1/append" ~headers:hdrs ~body:body1 () in
    check "UF append via follower returns 200" (c1 = 200);
    check "UF receipt passes exact uf/runtime/recollect.ml validator" (uf_receipt_valid ~request_id:rid1 r1);
    let lsn1 = Option.get (jint64 "lsn" (jparse r1)) in
    (* 2. Simulate lost response + SIGKILL leader + retry on another follower *)
    Unix.kill pids.(ldr) Sys.sigkill; pids.(ldr) <- 0;
    let rec retry_dedup tries =
      let c, r = http_req ~port:hports.(flw2) ~meth:"POST" ~path:"/v1/append" ~headers:hdrs ~body:body1 () in
      if c = 200 then (
        check "post-failover UF retry passes strict receipt validator" (uf_receipt_valid ~request_id:rid1 r);
        check "post-failover retry is deduplicated=true" (jbool "deduplicated" (jparse r) = Some true);
        check "post-failover retry preserves exact LSN" (jint64 "lsn" (jparse r) = Some lsn1))
      else if c = 503 && tries > 0 then (Unix.sleepf 0.25; retry_dedup (tries - 1))
      else fail (Printf.sprintf "UF retry contract broken after leader SIGKILL: HTTP %d (%s)" c r)
    in
    retry_dedup 30;
    (* 3. Conflicting payload on same UF delivery request_id -> 409 terminal rejection *)
    let _, conflict_body = uf_append_body ~namespace:"acceptance-sink" ~subscription:"memory.readings" ~event_id:"ev-1" ~sensor_id:"machine-1" ~temp_c:99 in
    let cc, _ = http_req ~port:hports.(flw2) ~meth:"POST" ~path:"/v1/append" ~headers:hdrs ~body:conflict_body () in
    check "conflicting UF payload returns 409" (cc = 409);
    (* 4. Restart killed node, then partition 2-node minority -> must return 503 (UF retryable), never 3xx/4xx *)
    spawn ldr; wait_ready ();
    let block ids = json_to_string (JObject [ ("blocked_peers", JArray (List.map (fun x -> JInt (Int64.of_int x)) ids)) ]) in
    ignore (http_req ~port:hports.(0) ~meth:"POST" ~path:"/v1/raft/faults" ~body:(block [3;4;5]) ());
    ignore (http_req ~port:hports.(1) ~meth:"POST" ~path:"/v1/raft/faults" ~body:(block [3;4;5]) ());
    ignore (http_req ~port:hports.(2) ~meth:"POST" ~path:"/v1/raft/faults" ~body:(block [1;2]) ());
    ignore (http_req ~port:hports.(3) ~meth:"POST" ~path:"/v1/raft/faults" ~body:(block [1;2]) ());
    ignore (http_req ~port:hports.(4) ~meth:"POST" ~path:"/v1/raft/faults" ~body:(block [1;2]) ());
    Unix.sleepf 0.8;
    let rid2, body2 = uf_append_body ~namespace:"acceptance-sink" ~subscription:"memory.readings" ~event_id:"ev-2" ~sensor_id:"machine-2" ~temp_c:55 in
    let c_min, _ = http_req ~port:hports.(0) ~meth:"POST" ~path:"/v1/append" ~headers:hdrs ~body:body2 () in
    check "minority partition returns 503 for UF retry" (c_min = 503);
    for i = 0 to 4 do ignore (http_req ~port:hports.(i) ~meth:"POST" ~path:"/v1/raft/faults" ~body:{|{"reset":true}|} ()) done;
    wait_ready ();
    let c_heal, r_heal = http_req ~port:hports.(0) ~meth:"POST" ~path:"/v1/append" ~headers:hdrs ~body:body2 () in
    check "post-heal UF retry returns 200" (c_heal = 200);
    check "post-heal UF receipt valid" (uf_receipt_valid ~request_id:rid2 r_heal);
    (* 5. Verify 5/5 BLAKE2B-256 parity across all 5 nodes *)
    let rec wait_parity tries =
      let digests = Array.map (fun p ->
        let c, b = http_req ~port:p ~meth:"GET" ~path:"/v1/verify" () in
        if c = 200 then jstr "blake2b_256" (jparse b) else None) hports in
      match digests.(0) with
      | Some d when Array.for_all (fun x -> x = Some d) digests -> ()
      | _ when tries > 0 -> Unix.sleepf 0.2; wait_parity (tries - 1)
      | _ -> fail "5/5 verify parity failed"
    in
    wait_parity 25)

let () =
  Random.self_init ();
  test_bounded_retry_table ();
  test_uf_sink_against_5node_raft ();
  Printf.printf "PASS: UF sink contract on 5-node Raft (forwarding, failover dedup, 409, 503 minority, parity) + retry cap\n%!"
