(* Adversarial HTTP stress-tester for a live Recollect Raft cluster.
   Exercises only the public HTTP and /v1/raft/* node-participation APIs. *)

open Recollect
open Http_json

type node = { id : int; host : string; port : int }
type ack_rec = { key : string; payload : string; lsn : int64; req_id : string }

type state = {
  mu : Mutex.t; mutable lineage : string option;
  by_lsn : (int64, string) Hashtbl.t; by_req : (string, ack_rec) Hashtbl.t; acked : (string, ack_rec) Hashtbl.t;
  mutable max_lsn : int64; mutable ok_writes : int; mutable unresolved : int; mutable net_errs : int;
  mutable dedup_ok : int; mutable conflict_ok : int; mutable lin_ok : int; mutable failures : string list;
}

let fail_exit msg = Printf.eprintf "[FAIL] %s\n%!" msg; exit 1
let with_lock st f = Mutex.lock st.mu; Fun.protect ~finally:(fun () -> Mutex.unlock st.mu) f
let add_fail st msg = with_lock st (fun () -> st.failures <- msg :: st.failures)
let inc_net st = with_lock st (fun () -> st.net_errs <- st.net_errs + 1)
let inc_unres st = with_lock st (fun () -> st.unresolved <- st.unresolved + 1)

let parse_node s =
  try
    let at = String.index s '@' and col = String.rindex s ':' in
    let id = int_of_string (String.sub s 0 at) and host = String.sub s (at + 1) (col - at - 1) in
    let port = int_of_string (String.sub s (col + 1) (String.length s - col - 1)) in
    if id <= 0 || host = "" || port < 1 || port > 65535 then raise Exit;
    { id; host; port }
  with _ -> raise (Arg.Bad ("invalid node spec (want id@host:port): " ^ s))

let http_req n ~meth ~path ?(body = "") () =
  try
    match Unix.getaddrinfo n.host (string_of_int n.port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] with
    | [] -> Error ("no address for " ^ n.host)
    | ai :: _ ->
        let fd = Unix.socket ai.ai_family ai.ai_socktype ai.ai_protocol in
        Fun.protect ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ()) (fun () ->
          Unix.setsockopt fd Unix.TCP_NODELAY true;
          Unix.setsockopt_float fd Unix.SO_RCVTIMEO 3.5; Unix.setsockopt_float fd Unix.SO_SNDTIMEO 2.5;
          let rec conn () = try Unix.connect fd ai.ai_addr with Unix.Unix_error (Unix.EINTR, _, _) -> conn () in
          conn ();
          let req = Printf.sprintf "%s %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
            meth path n.host n.port (String.length body) body in
          let rec send off =
            if off < String.length req then
              match Unix.write_substring fd req off (String.length req - off) with
              | k -> send (off + k) | exception Unix.Unix_error (Unix.EINTR, _, _) -> send off
          in
          send 0;
          let buf = Buffer.create 512 and tmp = Bytes.create 4096 in
          let rec recv () =
            match Unix.read fd tmp 0 4096 with
            | 0 -> () | k -> Buffer.add_subbytes buf tmp 0 k; recv ()
            | exception Unix.Unix_error (Unix.EINTR, _, _) -> recv ()
          in
          recv ();
          let raw = Buffer.contents buf in
          let rec find i =
            if i + 3 >= String.length raw then None else if String.sub raw i 4 = "\r\n\r\n" then Some i else find (i + 1)
          in
          match find 0 with
          | None -> Error "truncated HTTP response"
          | Some idx ->
              let hdr = String.sub raw 0 idx and b = String.sub raw (idx + 4) (String.length raw - idx - 4) in
              let line = List.hd (String.split_on_char '\r' hdr) in
              (match String.split_on_char ' ' line with
              | _ :: code :: _ -> (match int_of_string_opt code with Some c -> Ok (c, b) | None -> Error ("bad status: " ^ line))
              | _ -> Error ("malformed status: " ^ line)))
  with Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s: %s" fn (Unix.error_message e))

let jparse s = match Json_parser.parse s with Ok j -> Some j | Error _ -> None
let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> Some s | _ -> None
let jint64 k j = match jfield k j with Some (JInt n) -> Some n | _ -> None
let jbool k j = match jfield k j with Some (JBool b) -> Some b | _ -> None

let append_body ~req_id ~key ~payload =
  json_to_string (JObject [
    ("request_id", JString req_id); ("schema", JString "uf.topic:stress@1"); ("author", JString "adversary:v1");
    ("entity_type", JString "kv"); ("key", JString key); ("valid_from_ms", JInt 1000L); ("payload", JString payload) ])

let pick_other nodes rng avoid_id =
  let len = Array.length nodes in
  if len <= 1 then nodes.(0)
  else let idx = Random.State.int rng len in if nodes.(idx).id <> avoid_id then nodes.(idx) else nodes.((idx + 1) mod len)

let record_ack st ~lineage ~rec_ =
  with_lock st (fun () ->
    (match st.lineage with
    | None -> st.lineage <- Some lineage
    | Some exp when exp <> lineage -> st.failures <- Printf.sprintf "lineage mismatch: %s vs %s" lineage exp :: st.failures
    | Some _ -> ());
    (match Hashtbl.find_opt st.by_lsn rec_.lsn with
    | Some prev when prev <> rec_.req_id ->
        st.failures <- Printf.sprintf "LSN %Ld shared by %s and %s" rec_.lsn prev rec_.req_id :: st.failures
    | _ -> Hashtbl.replace st.by_lsn rec_.lsn rec_.req_id);
    (match Hashtbl.find_opt st.by_req rec_.req_id with
    | Some prev when prev.lsn <> rec_.lsn ->
        st.failures <- Printf.sprintf "req %s got LSN %Ld and %Ld" rec_.req_id prev.lsn rec_.lsn :: st.failures
    | _ -> Hashtbl.replace st.by_req rec_.req_id rec_);
    Hashtbl.replace st.acked rec_.key rec_;
    if rec_.lsn > st.max_lsn then st.max_lsn <- rec_.lsn;
    st.ok_writes <- st.ok_writes + 1)

let check_linearizable st target rec_ =
  match http_req target ~meth:"GET" ~path:("/v1/entity?type=kv&key=" ^ rec_.key) () with
  | Error _ -> inc_net st | Ok (503, _) -> inc_unres st
  | Ok (200, b) -> (
      match Option.bind (jparse b) (fun j -> Option.map (fun l -> (l, jstr "payload" j)) (jint64 "lsn" j)) with
      | Some (rlsn, Some rpay) when rlsn >= rec_.lsn && rpay = rec_.payload -> with_lock st (fun () -> st.lin_ok <- st.lin_ok + 1)
      | _ -> add_fail st (Printf.sprintf "linearizable read stale/bad on node %d for %s (want >=%Ld/%s): %s" target.id rec_.key rec_.lsn rec_.payload b))
  | Ok (c, b) -> add_fail st (Printf.sprintf "linearizable read violation on node %d for %s: HTTP %d (%s)" target.id rec_.key c b)

let check_dedup st target rec_ =
  match http_req target ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~req_id:rec_.req_id ~key:rec_.key ~payload:rec_.payload) () with
  | Error _ -> inc_net st | Ok (503, _) -> inc_unres st
  | Ok (200, r) -> (
      match jparse r with
      | Some j when jbool "deduplicated" j = Some true && jint64 "lsn" j = Some rec_.lsn
                    && jstr "request_id" j = Some rec_.req_id && with_lock st (fun () -> st.lineage = jstr "lineage" j) ->
          with_lock st (fun () -> st.dedup_ok <- st.dedup_ok + 1)
      | _ -> add_fail st (Printf.sprintf "dedup invariant failed on node %d for %s: %s" target.id rec_.req_id r))
  | Ok (c, r) -> add_fail st (Printf.sprintf "dedup retry HTTP %d on node %d: %s" c target.id r)

let check_conflict st target rec_ =
  let body = append_body ~req_id:rec_.req_id ~key:rec_.key ~payload:(rec_.payload ^ "-CONFLICT") in
  match http_req target ~meth:"POST" ~path:"/v1/append" ~body () with
  | Error _ -> inc_net st | Ok (503, _) -> inc_unres st
  | Ok (409, _) -> with_lock st (fun () -> st.conflict_ok <- st.conflict_ok + 1)
  | Ok (c, r) -> add_fail st (Printf.sprintf "conflict probe HTTP %d (want 409) on node %d: %s" c target.id r)

let worker_loop ~seed ~rounds ~nemesis_done ~nodes ~st wid =
  let rng = Random.State.make [| (seed * 997) + wid + 1 |] and r = ref 0 in
  while (!r < rounds || (not !nemesis_done && !r < rounds * 4)) && with_lock st (fun () -> st.failures = []) do
    let target = nodes.(Random.State.int rng (Array.length nodes)) in
    let req_id = Printf.sprintf "adv-%d-w%d-r%d" seed wid !r and key = Printf.sprintf "k-%d-%d-%d" seed wid !r in
    let payload = Printf.sprintf "p-%d-%d-%d-%06x" seed wid !r (Random.State.int rng 0xffffff) in
    (match http_req target ~meth:"POST" ~path:"/v1/append" ~body:(append_body ~req_id ~key ~payload) () with
    | Error _ -> inc_net st | Ok (503, _) -> inc_unres st
    | Ok (200, resp) -> (
        match Option.bind (jparse resp) (fun j ->
          match (jstr "outcome" j, jstr "request_id" j, jstr "lineage" j, jint64 "lsn" j) with
          | Some "committed", Some rid, Some lin, Some lsn when rid = req_id -> Some (lin, lsn) | _ -> None) with
        | Some (lin, lsn) ->
            let rec_ = { key; payload; lsn; req_id } and other = pick_other nodes rng target.id in
            record_ack st ~lineage:lin ~rec_;
            if !r mod 2 = 0 then check_linearizable st other rec_;
            if !r mod 3 = 0 then check_dedup st other rec_;
            if !r mod 4 = 0 then check_conflict st other rec_
        | None -> add_fail st (Printf.sprintf "bad 200 receipt on node %d for %s: %s" target.id req_id resp))
    | Ok (c, resp) -> add_fail st (Printf.sprintf "UF retry contract violated on node %d: HTTP %d (%s)" target.id c resp));
    incr r; Thread.delay 0.015
  done

let post_fault st n body =
  match http_req n ~meth:"POST" ~path:"/v1/raft/faults" ~body () with
  | Ok (403, r) -> add_fail st (Printf.sprintf "fault API disabled (403) on node %d: %s" n.id r)
  | _ -> ()

let heal_all st nodes = Array.iter (fun n -> post_fault st n {|{"reset":true}|}) nodes

let find_leader nodes =
  let one n = match http_req n ~meth:"GET" ~path:"/v1/raft/status" () with
    | Ok (200, b) -> Option.map (fun j -> (n, jstr "role" j, jint64 "leader" j)) (jparse b) | _ -> None in
  let stats = Array.to_list nodes |> List.filter_map one in
  match List.find_opt (fun (_, role, _) -> role = Some "leader") stats with
  | Some (n, _, _) -> Some n
  | None -> List.find_map (fun (_, _, lid) -> Option.bind lid (fun id -> Array.to_list nodes |> List.find_opt (fun n -> Int64.of_int n.id = id))) stats

let block_json ids = json_to_string (JObject [ ("blocked_peers", JArray (List.map (fun id -> JInt (Int64.of_int id)) ids)) ])

let nemesis_loop ~nodes ~st ~nemesis_done =
  let nlen = Array.length nodes and leader_or_0 () = Option.value (find_leader nodes) ~default:nodes.(0) in
  Fun.protect ~finally:(fun () -> heal_all st nodes; nemesis_done := true) (fun () ->
    Thread.delay 0.25;
    if nlen >= 3 then (
      let leader = leader_or_0 () in
      let flws = Array.to_list nodes |> List.filter (fun n -> n.id <> leader.id) in
      let k = min 2 (max 1 (List.length flws - (nlen / 2))) in
      let blocked = List.filteri (fun i _ -> i < k) flws |> List.map (fun n -> n.id) in
      Printf.printf "  [nemesis] asymmetric partition: leader %d blocks %s\n%!" leader.id (block_json blocked);
      post_fault st leader (block_json blocked); Thread.delay 0.4; heal_all st nodes; Thread.delay 0.25;
      let leader = leader_or_0 () in
      let flws = Array.to_list nodes |> List.filter (fun n -> n.id <> leader.id) in
      let minor_extra = max 0 ((nlen / 2) - 1) in
      let side_a = leader :: List.filteri (fun i _ -> i < minor_extra) flws in
      let side_b = List.filteri (fun i _ -> i >= minor_extra) flws in
      let ids_a = List.map (fun n -> n.id) side_a and ids_b = List.map (fun n -> n.id) side_b in
      Printf.printf "  [nemesis] majority/minority split isolating leader %d\n%!" leader.id;
      List.iter (fun n -> post_fault st n (block_json ids_b)) side_a;
      List.iter (fun n -> post_fault st n (block_json ids_a)) side_b;
      Thread.delay 0.8; heal_all st nodes; Thread.delay 0.4);
    Printf.printf "  [nemesis] loss=20%% dup=15%% delay=25ms\n%!";
    Array.iter (fun n -> post_fault st n {|{"drop_pct":20,"dup_pct":15,"delay_ms":25}|}) nodes;
    Thread.delay 0.55; heal_all st nodes; Thread.delay 0.25;
    let target = leader_or_0 () in
    Printf.printf "  [nemesis] pause node %d for 300ms\n%!" target.id;
    post_fault st target {|{"paused":true}|}; Thread.delay 0.3; post_fault st target {|{"paused":false}|}; Thread.delay 0.25;
    (match (nlen >= 2, find_leader nodes) with
    | true, Some leader -> (
        match Array.to_list nodes |> List.find_opt (fun n -> n.id <> leader.id) with
        | Some flw ->
            Printf.printf "  [nemesis] transfer-leader %d -> %d\n%!" leader.id flw.id;
            ignore (http_req leader ~meth:"POST" ~path:"/v1/raft/transfer-leader" ~body:(Printf.sprintf {|{"target_id":%d}|} flw.id) ());
            Thread.delay 0.4
        | None -> ())
    | _ -> ());
    let snap = leader_or_0 () in
    Printf.printf "  [nemesis] forced snapshot on node %d\n%!" snap.id;
    ignore (http_req snap ~meth:"POST" ~path:"/v1/raft/snapshot" ~body:"{}" ()); Thread.delay 0.3)

let wait_verify_parity nodes min_lsn =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let one n = match http_req n ~meth:"GET" ~path:"/v1/verify" () with
    | Ok (200, b) -> (match jparse b with
        | Some j when jbool "ok" j = Some true -> (match (jint64 "records" j, jint64 "last_lsn" j, jstr "blake2b_256" j) with
            | Some r, Some l, Some d -> Ok (r, l, d) | _ -> Error ("bad verify json: " ^ b))
        | _ -> Error ("verify not ok: " ^ b))
    | Ok (c, b) -> Error (Printf.sprintf "HTTP %d: %s" c b) | Error e -> Error e
  in
  let rec loop () =
    let res = Array.map one nodes in
    match res.(0) with
    | Ok ((_, l0, _) as d0) when l0 >= min_lsn && Array.for_all (fun r -> r = Ok d0) res -> d0
    | _ when Unix.gettimeofday () < deadline -> Thread.delay 0.2; loop ()
    | _ ->
        Array.iteri (fun i r ->
          let s = match r with Ok (rc, l, d) -> Printf.sprintf "rec=%Ld lsn=%Ld dig=%s" rc l d | Error e -> e in
          Printf.eprintf "  node %d verify: %s\n%!" nodes.(i).id s) res;
        fail_exit "cluster /v1/verify parity timed out"
  in
  loop ()

let verify_all_acked nodes st =
  let items = with_lock st (fun () -> Hashtbl.fold (fun _ v acc -> v :: acc) st.acked []) in
  List.iteri (fun i rec_ ->
    let target = nodes.(i mod Array.length nodes) and path = "/v1/entity?type=kv&key=" ^ rec_.key in
    let deadline = Unix.gettimeofday () +. 6.0 in
    let rec check () =
      match http_req target ~meth:"GET" ~path () with
      | Ok (200, b) -> (
          match jparse b with
          | Some j when jbool "found" j = Some true && jstr "payload" j = Some rec_.payload
                        && jint64 "lsn" j = Some rec_.lsn && jstr "request_id" j = Some rec_.req_id -> ()
          | _ -> fail_exit (Printf.sprintf "final readback mismatch for %s on node %d: %s" rec_.key target.id b))
      | Ok (503, _) | Error _ when Unix.gettimeofday () < deadline -> Thread.delay 0.1; check ()
      | Ok (c, b) -> fail_exit (Printf.sprintf "final readback %s HTTP %d: %s" rec_.key c b)
      | Error e -> fail_exit (Printf.sprintf "final readback %s error: %s" rec_.key e)
    in
    check ()) items

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let nodes_arg = ref "" and rounds = ref 40 and workers = ref 4 and seed = ref 42 in
  Arg.parse
    [ ("--nodes", Arg.Set_string nodes_arg, "LIST id@host:port,..."); ("--rounds", Arg.Set_int rounds, "N Min rounds/worker (default: 40)");
      ("--workers", Arg.Set_int workers, "N Writer threads (default: 4)"); ("--seed", Arg.Set_int seed, "N RNG seed (default: 42)") ]
    (fun s -> raise (Arg.Bad ("unexpected argument: " ^ s)))
    "raft_adversary --nodes id@host:port,... [--rounds 40] [--workers 4] [--seed 42]";
  if String.trim !nodes_arg = "" then fail_exit "--nodes is required";
  let nodes = String.split_on_char ',' !nodes_arg |> List.map parse_node |> Array.of_list in
  let st =
    { mu = Mutex.create (); lineage = None; by_lsn = Hashtbl.create 256; by_req = Hashtbl.create 256;
      acked = Hashtbl.create 256; max_lsn = 0L; ok_writes = 0; unresolved = 0; net_errs = 0;
      dedup_ok = 0; conflict_ok = 0; lin_ok = 0; failures = [] }
  in
  Printf.printf "=== Raft Adversary (%d nodes, %d workers, %d rounds, seed=%d) ===\n%!" (Array.length nodes) !workers !rounds !seed;
  let nemesis_done = ref false in
  let wts = Array.init !workers (fun wid -> Thread.create (worker_loop ~seed:!seed ~rounds:!rounds ~nemesis_done ~nodes ~st) wid) in
  let nt = Thread.create (fun () -> nemesis_loop ~nodes ~st ~nemesis_done) () in
  Thread.join nt; Array.iter Thread.join wts; heal_all st nodes;
  if st.failures <> [] then (List.iter (Printf.eprintf "  VIOLATION: %s\n%!") (List.rev st.failures); fail_exit "invariant violations detected");
  if st.ok_writes = 0 then fail_exit "zero acknowledged writes during stress run";
  let recs, last_lsn, dig = wait_verify_parity nodes st.max_lsn in
  (match Hashtbl.to_seq_values st.acked () with
  | Seq.Cons (s, _) -> if st.dedup_ok = 0 then check_dedup st nodes.(0) s; if st.conflict_ok = 0 then check_conflict st nodes.(0) s
  | Seq.Nil -> ());
  if st.failures <> [] then (List.iter (Printf.eprintf "  VIOLATION: %s\n%!") (List.rev st.failures); fail_exit "post-heal invariant violations");
  verify_all_acked nodes st;
  Printf.printf "[PASS] acked=%d unresolved_503=%d net_errs=%d dedup=%d conflict=%d lin_reads=%d verify=(records=%Ld last_lsn=%Ld blake2b=%s)\n%!"
    st.ok_writes st.unresolved st.net_errs st.dedup_ok st.conflict_ok st.lin_ok recs last_lsn
    (if String.length dig >= 16 then String.sub dig 0 16 else dig)
