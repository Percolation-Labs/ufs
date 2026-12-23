(* Tests for Checkpoint.prune, Checkpoint_auto background saving + cold
   Snapshot_cache resume, and mid-traffic 5-node Raft live leader drain. *)

open Recollect
open Http_json

let fail msg = failwith ("FAIL: " ^ msg)
let check msg cond = if not cond then fail msg
let ok = function Ok x -> x | Error e -> fail e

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

let http_req ?(timeout = 4.0) ~port ~meth ~path ?(body = "") () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
    Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    let req = Printf.sprintf
      "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      meth path port (String.length body) body in
    let rec send off =
      if off < String.length req then send (off + Unix.write_substring fd req off (String.length req - off)) in
    send 0;
    let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
    let rec recv () =
      match Unix.read fd tmp 0 4096 with
      | 0 -> () | n -> Buffer.add_subbytes buf tmp 0 n; recv ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv () in
    recv ();
    let raw = Buffer.contents buf in
    let rec find i =
      if i + 3 >= String.length raw then fail "bad http"
      else if String.sub raw i 4 = "\r\n\r\n" then i else find (i + 1) in
    let sep = find 0 in
    let line = List.hd (String.split_on_char '\r' (String.sub raw 0 sep)) in
    (int_of_string (List.nth (String.split_on_char ' ' line) 1),
     String.sub raw (sep + 4) (String.length raw - sep - 4)))

let jparse s = match Json_parser.parse s with Ok j -> j | Error e -> fail ("bad json: " ^ e)
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jbool k j = match jfield k j with Some (JBool b) -> Some b | _ -> None
let append_body ~rid ~key ~payload =
  json_to_string (JObject [
    ("request_id", JString rid); ("schema", JString "uf.drain:v1@1"); ("author", JString "test:v1");
    ("entity_type", JString "kv"); ("key", JString key); ("valid_from_ms", JInt 1000L); ("payload", JString payload) ])
let find_recollectd () =
  List.find Sys.file_exists [ "../bin/recollectd.exe"; "_build/default/bin/recollectd.exe"; "./bin/recollectd.exe" ]

let spawn_node ~exe ~dir ~id ~hport ~rport ~peers ~lineage () =
  let ndir = Filename.concat dir (Printf.sprintf "n%d" id) in
  if not (Sys.file_exists ndir) then Unix.mkdir ndir 0o755;
  let dn = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o644 in
  let log = Unix.openfile (Filename.concat dir (Printf.sprintf "n%d.log" id)) [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644 in
  let args = [| exe; "--host"; "127.0.0.1"; "--port"; string_of_int hport; "--dir"; ndir; "--stream"; "drain";
    "--checkpoint-every"; "25"; "--keep-checkpoints"; "2"; "--drain-ms"; "2000"; "--raft-id"; string_of_int id;
    "--raft-port"; string_of_int rport; "--raft-lineage"; lineage; "--raft-peers"; peers |] in
  let pid = Unix.create_process exe args dn log log in
  Unix.close dn; Unix.close log; pid
let dump_logs dir =
  for id = 1 to 5 do
    let p = Filename.concat dir (Printf.sprintf "n%d.log" id) in
    if Sys.file_exists p then let s = In_channel.with_open_bin p In_channel.input_all in
      if String.trim s <> "" then Printf.eprintf "--- n%d.log ---\n%s\n%!" id s
  done

let wait_ready ports =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec loop () =
    if List.for_all (fun p -> try fst (http_req ~timeout:1.5 ~port:p ~meth:"GET" ~path:"/ready" ()) = 200 with _ -> false) ports then ()
    else if Unix.gettimeofday () >= deadline then fail "cluster /ready timeout"
    else (Thread.delay 0.1; loop ()) in
  loop ()

let find_leader id_ports =
  List.find_map (fun (id, p) ->
    match (try Some (http_req ~timeout:1.5 ~port:p ~meth:"GET" ~path:"/v1/raft/status" ()) with _ -> None) with
    | Some (200, b) when jstr "role" (jparse b) = Some "leader" -> Some (id, p)
    | _ -> None) id_ports

let wait_parity ports =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec loop () =
    let ds = List.map (fun p ->
      try let c, b = http_req ~timeout:2.0 ~port:p ~meth:"GET" ~path:"/v1/verify" () in
          if c = 200 then jstr "blake2b_256" (jparse b) else None
      with _ -> None) ports in
    match ds with
    | Some d :: _ when List.for_all (fun x -> x = Some d) ds -> d
    | _ when Unix.gettimeofday () < deadline -> Thread.delay 0.15; loop ()
    | _ -> fail "cluster BLAKE2B-256 parity timeout" in
  loop ()

let count_ckpt_files ~dir =
  let cdir = Filename.concat dir "checkpoints" in
  try Array.fold_left (fun acc n ->
    if String.starts_with ~prefix:"ckpt-" n && String.ends_with ~suffix:".rcl" n then acc + 1 else acc)
    0 (Sys.readdir cdir)
  with Sys_error _ | Unix.Unix_error _ -> 0

(* Test 1: Auto-checkpoint & bounded pruning + cold-restart Checkpoint resume *)
let test_1_auto_checkpoint_and_prune () =
  let dir = mk_tmp "ufs-auto-ckpt" in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () ->
    let store = ok (Disk_store.open_store ~dir ~stream:"auto" ()) in
    let mu = Mutex.create () in
    let with_store f = Mutex.lock mu; Fun.protect ~finally:(fun () -> Mutex.unlock mu) (fun () -> f store) in
    let auto = Checkpoint_auto.start ~dir ~every_lsn:20L ~keep:2 ~poll_ms:25 ~with_store () in
    Fun.protect ~finally:(fun () -> Checkpoint_auto.stop auto; Disk_store.close store) (fun () ->
      let mk_inp i : Disk_store.append_input = {
        request_id = Printf.sprintf "ac-%d" i; commit_ts_ms = Int64.of_int (1000 + i);
        valid_from_ms = 1000L; valid_to_ms = None; entity_type = "item";
        key = Printf.sprintf "k-%d" (i mod 25); kind = Frame.Live;
        schema = "auto.test@1"; author = "tester"; basis = []; refs = [];
        payload = Printf.sprintf "{\"n\":%d}" i; expected_rev = None; expected_lsn = None } in
      let wait_saved target =
        let dl = Unix.gettimeofday () +. 5.0 in
        while Checkpoint_auto.saved_count auto < target && Unix.gettimeofday () < dl do Thread.delay 0.02 done;
        check (Printf.sprintf "expected saved_count >= %d" target) (Checkpoint_auto.saved_count auto >= target) in
      for b = 0 to 2 do
        with_store (fun s -> ignore (Disk_store.append_batch s (List.init 25 (fun j -> mk_inp ((b * 25) + j + 1)))));
        wait_saved (b + 1)
      done;
      let ckpts = Checkpoint.list ~dir in
      check "saved_count >= 2" (Checkpoint_auto.saved_count auto >= 2);
      check "pruning kept <= 2 valid checkpoints" (List.length ckpts >= 1 && List.length ckpts <= 2);
      check "pruning kept <= 2 ckpt files on disk" (count_ckpt_files ~dir <= 2);
      Checkpoint_auto.stop auto;
      ignore (Disk_store.append_batch store (List.init 5 (fun j -> mk_inp (76 + j))));
      let st = Disk_store.stats store in
      let known_at = st.committed_lsn and cache = Snapshot_cache.create ~max_entries:4 () in
      let res = Snapshot_cache.get cache store ~known_at ~valid_at:Int64.max_int ~retraction_policy:Reconstruct.Reappear_earlier in
      let ref_snap = Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream)
        ~retraction_policy:Reconstruct.Reappear_earlier ~known_at ~valid_at:Int64.max_int (Disk_store.committed_frames store) in
      check "cold Snapshot_cache resumes from Checkpoint" (res.source = Snapshot_cache.Checkpoint);
      check "cold Checkpoint resume matches full reconstruct hash" (res.snapshot.canonical_hash = ref_snap.canonical_hash);
      if List.length ckpts = 2 then (
        check "explicit prune keep=1 removes 1" (Checkpoint.prune ~dir ~keep:1 = 1);
        check "explicit prune keep=1 leaves 1" (List.length (Checkpoint.list ~dir) = 1));
      Printf.printf "  [PASS] Test 1: Auto-checkpoint, bounded pruning (keep=2) & cold Checkpoint resume parity\n%!"))

(* Test 2: Mid-traffic 5-node Raft live leader drain reliability proof *)
let test_2_mid_traffic_raft_drain () =
  let dir = mk_tmp "ufs-drain-proof" and exe = find_recollectd () in
  let hp = Array.init 5 (fun _ -> free_port ()) and rp = Array.init 5 (fun _ -> free_port ()) in
  let peers5 = String.concat "," (List.init 5 (fun i -> Printf.sprintf "%d@127.0.0.1:%d" (i + 1) rp.(i))) in
  let pids = Array.make 5 0 in
  let kill_all () =
    for i = 0 to 4 do
      if pids.(i) > 0 then (
        (try Unix.kill pids.(i) Sys.sigkill with _ -> ());
        (try ignore (Unix.waitpid [ Unix.WNOHANG ] pids.(i)) with _ -> ());
        pids.(i) <- 0)
    done in
  Fun.protect ~finally:(fun () -> kill_all (); Thread.delay 0.15; rm_rf dir) (fun () ->
    try
      for i = 0 to 4 do
        pids.(i) <- spawn_node ~exe ~dir ~id:(i + 1) ~hport:hp.(i) ~rport:rp.(i) ~peers:peers5 ~lineage:"drain-proof" ()
      done;
      let ports5 = List.init 5 (fun i -> hp.(i)) and id_ports5 = List.init 5 (fun i -> (i + 1, hp.(i))) in
      wait_ready ports5;
      let mu = Mutex.create () and acked = ref [] and fatal = ref None and err_4xx = Atomic.make 0 in
      let set_fatal msg = Mutex.lock mu; if !fatal = None then fatal := Some msg; Mutex.unlock mu in
      let worker w =
        for k = 1 to 40 do
          let rid = Printf.sprintf "w%d-k%d" w k and key = Printf.sprintf "k-%d-%d" w k in
          let payload = Printf.sprintf "v-%d-%d" w k in
          let body = append_body ~rid ~key ~payload in
          let rec send idx tries =
            match (try Some (http_req ~timeout:3.0 ~port:hp.(idx mod 5) ~meth:"POST" ~path:"/v1/append" ~body ()) with _ -> None) with
            | Some (200, _) -> Mutex.lock mu; acked := (rid, key, payload) :: !acked; Mutex.unlock mu
            | Some (c, b) when c >= 400 && c < 500 -> Atomic.incr err_4xx; set_fatal (Printf.sprintf "HTTP %d on %s: %s" c rid b)
            | Some (503, _) | None when tries > 0 -> Thread.delay 0.04; send (idx + 1) (tries - 1)
            | Some (c, b) -> set_fatal (Printf.sprintf "unexpected HTTP %d on %s: %s" c rid b)
            | None -> set_fatal ("exhausted retries on " ^ rid) in
          send (w + k) 80
        done in
      let t1 = Thread.create worker 1 and t2 = Thread.create worker 2 in
      let dl_start = Unix.gettimeofday () +. 6.0 in
      let rec await_inflight () =
        Mutex.lock mu; let n = List.length !acked in Mutex.unlock mu;
        if n < 6 && Unix.gettimeofday () < dl_start then (Thread.delay 0.02; await_inflight ()) in
      await_inflight ();
      let lid, lp = Option.get (find_leader id_ports5) in
      let dc, db = http_req ~timeout:5.0 ~port:lp ~meth:"POST" ~path:"/v1/raft/drain" ~body:{|{"timeout_ms":2000}|} () in
      check (Printf.sprintf "drain expected 200, got %d: %s" dc db) (dc = 200 && jbool "draining" (jparse db) = Some true);
      let rc, _ = http_req ~timeout:2.0 ~port:lp ~meth:"GET" ~path:"/ready" () in
      check (Printf.sprintf "drained leader /ready expected 503, got %d" rc) (rc = 503);
      let sc, sb = http_req ~timeout:2.0 ~port:lp ~meth:"GET" ~path:"/v1/raft/status" () in
      check "drained leader stepped down" (sc = 200 && jstr "role" (jparse sb) <> Some "leader");
      let surv_id_ports = List.filter (fun (id, _) -> id <> lid) id_ports5 in
      let dl_ld = Unix.gettimeofday () +. 8.0 in
      let rec wait_new_leader () =
        match find_leader surv_id_ports with
        | Some (nlid, _) when nlid <> lid -> nlid
        | _ when Unix.gettimeofday () < dl_ld -> Thread.delay 0.05; wait_new_leader ()
        | _ -> fail "no surviving voter took leadership after drain" in
      let new_lid = wait_new_leader () in
      (try Unix.kill pids.(lid - 1) Sys.sigterm with _ -> ());
      Thread.join t1; Thread.join t2;
      check (Printf.sprintf "zero HTTP 4xx errors during drain (got %d)" (Atomic.get err_4xx)) (Atomic.get err_4xx = 0);
      (match !fatal with None -> () | Some e -> fail e);
      check (Printf.sprintf "all 80 concurrent writes committed (got %d)" (List.length !acked)) (List.length !acked = 80);
      let surv_ports = List.map snd surv_id_ports in
      let digest = wait_parity surv_ports and read_p = List.hd surv_ports in
      List.iter (fun (rid, key, payload) ->
        let path = Printf.sprintf "/v1/entity?type=kv&key=%s" key in
        let rec rd tries =
          match (try Some (http_req ~timeout:2.0 ~port:read_p ~meth:"GET" ~path ()) with _ -> None) with
          | Some (200, b) ->
              let j = jparse b in
              check ("request_id mismatch for " ^ key) (jstr "request_id" j = Some rid);
              check ("payload mismatch for " ^ key) (jstr "payload" j = Some payload)
          | Some (503, _) | None when tries > 0 -> Thread.delay 0.05; rd (tries - 1)
          | Some (c, b) -> fail (Printf.sprintf "read %s failed HTTP %d: %s" key c b)
          | None -> fail ("read timeout for " ^ key) in
        rd 20) !acked;
      let dl_ck = Unix.gettimeofday () +. 4.0 in
      let rec wait_ckpt () =
        if List.exists (fun (id, _) -> Checkpoint.list ~dir:(Filename.concat dir (Printf.sprintf "n%d" id)) <> []) surv_id_ports then ()
        else if Unix.gettimeofday () >= dl_ck then fail "no automatic checkpoint created under surviving node dirs"
        else (Thread.delay 0.1; wait_ckpt ()) in
      wait_ckpt ();
      for id = 1 to 5 do
        let ndir = Filename.concat dir (Printf.sprintf "n%d" id) in
        check (Printf.sprintf "node %d retained <= 2 valid checkpoints" id) (List.length (Checkpoint.list ~dir:ndir) <= 2);
        check (Printf.sprintf "node %d retained <= 2 ckpt files on disk" id) (count_ckpt_files ~dir:ndir <= 2)
      done;
      Printf.printf "  [PASS] Test 2: Mid-traffic 5-node drain (L%d->L%d), 0 4xx, 80/80 readable, 4/4 parity (%s), auto-ckpt <=2\n%!"
        lid new_lid (String.sub digest 0 12)
    with exn -> dump_logs dir; raise exn)

let () =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Printf.printf "=== Auto-Checkpoint & Live Leader Drain Reliability Suite ===\n%!";
  test_1_auto_checkpoint_and_prune ();
  test_2_mid_traffic_raft_drain ();
  Printf.printf "ALL AUTO-CHECKPOINT & DRAIN TESTS PASSED.\n%!"
