(* Sustained soak and throughput/latency benchmark for a live Raft cluster. *)

open Recollect
open Http_json
open Raft_ctl_http

type stats = {
  mu : Mutex.t;
  mutable writes_ok : int;
  mutable writes_503 : int;
  mutable reads_ok : int;
  mutable reads_503 : int;
  mutable net_errs : int;
  mutable violations : string list;
  mutable write_ms : float list;
  mutable read_ms : float list;
}

let percentile xs p =
  match Array.of_list xs with
  | [||] -> 0.0
  | arr ->
      Array.sort Float.compare arr;
      let idx = min (Array.length arr - 1) (max 0 (int_of_float (Float.ceil (p *. float_of_int (Array.length arr))) - 1)) in
      arr.(idx)

let add_locked st f = Mutex.lock st.mu; Fun.protect ~finally:(fun () -> Mutex.unlock st.mu) f

let append_json ~rid ~key ~payload =
  json_to_string (JObject [
    ("request_id", JString rid); ("schema", JString "uf.soak:bench@1"); ("author", JString "cli:soak");
    ("entity_type", JString "soak"); ("key", JString key); ("valid_from_ms", JInt 1000L); ("payload", JString payload) ])

let worker ~run_tag ~nodes ~st ~deadline wid =
  let arr = Array.of_list nodes and rng = Random.State.make [| (wid + 1) * 4099 + (Int64.to_int run_tag land 0xffff) |] in
  let seq = ref 0 in
  while Unix.gettimeofday () < deadline && add_locked st (fun () -> st.violations = []) do
    let w_node = arr.(Random.State.int rng (Array.length arr)) in
    let key = Printf.sprintf "soak-%Ld-w%d-k%d" run_tag wid !seq in
    let rid = Printf.sprintf "soak-%Ld-w%d-r%d-%04x" run_tag wid !seq (Random.State.int rng 0xffff) in
    let payload = Printf.sprintf "val-%d-%d" wid !seq in
    let t0 = Unix.gettimeofday () in
    (match http_req ~timeout:4.0 w_node ~meth:"POST" ~path:"/v1/append" ~body:(append_json ~rid ~key ~payload) () with
    | Ok (200, _) ->
        let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
        add_locked st (fun () -> st.writes_ok <- st.writes_ok + 1; st.write_ms <- ms :: st.write_ms);
        let r_node = arr.(Random.State.int rng (Array.length arr)) in
        let tr = Unix.gettimeofday () in
        (match http_req ~timeout:4.0 r_node ~meth:"GET" ~path:("/v1/entity?type=soak&key=" ^ key) () with
        | Ok (200, b) ->
            let rms = (Unix.gettimeofday () -. tr) *. 1000.0 in
            (match Option.bind (jparse b) (jstr "payload") with
            | Some p when p = payload ->
                add_locked st (fun () -> st.reads_ok <- st.reads_ok + 1; st.read_ms <- rms :: st.read_ms)
            | _ -> add_locked st (fun () -> st.violations <- Printf.sprintf "read mismatch for %s on node %d" key r_node.id :: st.violations))
        | Ok (503, _) -> add_locked st (fun () -> st.reads_503 <- st.reads_503 + 1)
        | Ok (c, b) -> add_locked st (fun () -> st.violations <- Printf.sprintf "read HTTP %d on node %d: %s" c r_node.id b :: st.violations)
        | Error _ -> add_locked st (fun () -> st.net_errs <- st.net_errs + 1))
    | Ok (503, _) -> add_locked st (fun () -> st.writes_503 <- st.writes_503 + 1)
    | Ok (c, b) -> add_locked st (fun () -> st.violations <- Printf.sprintf "write HTTP %d on node %d: %s" c w_node.id b :: st.violations)
    | Error _ -> add_locked st (fun () -> st.net_errs <- st.net_errs + 1));
    incr seq
  done

let fault_wave ~nodes ~deadline =
  Fun.protect ~finally:(fun () -> List.iter (fun n -> ignore (http_req ~timeout:2.0 n ~meth:"POST" ~path:"/v1/raft/faults" ~body:{|{"reset":true}|} ())) nodes) (fun () ->
      let wave = ref 0 in
      while Unix.gettimeofday () < deadline -. 1.5 do
        Unix.sleepf 1.5;
        incr wave;
        match !wave mod 3 with
        | 1 ->
            Printf.printf "  [soak-fault] wave %d: 5%% drop + 15ms delay for 1.5s\n%!" !wave;
            List.iter (fun n -> ignore (http_req ~timeout:2.0 n ~meth:"POST" ~path:"/v1/raft/faults" ~body:{|{"drop_pct":5,"delay_ms":15}|} ())) nodes;
            Unix.sleepf 1.5;
            List.iter (fun n -> ignore (http_req ~timeout:2.0 n ~meth:"POST" ~path:"/v1/raft/faults" ~body:{|{"reset":true}|} ())) nodes
        | 2 -> (
            match find_leader nodes with
            | Some ldr -> (
                match List.find_opt (fun n -> n.id <> ldr.id) nodes with
                | Some flw ->
                    Printf.printf "  [soak-fault] wave %d: transfer-leader %d -> %d\n%!" !wave ldr.id flw.id;
                    ignore (http_req ~timeout:3.0 ldr ~meth:"POST" ~path:"/v1/raft/transfer-leader"
                              ~body:(Printf.sprintf {|{"target_id":%d}|} flw.id) ())
                | None -> ())
            | None -> ())
        | _ -> (
            match find_leader nodes with
            | Some ldr ->
                Printf.printf "  [soak-fault] wave %d: forced snapshot on leader %d\n%!" !wave ldr.id;
                ignore (http_req ~timeout:4.0 ldr ~meth:"POST" ~path:"/v1/raft/snapshot" ~body:"{}" ())
            | None -> ())
      done)

let cmd_soak ~duration_s ~workers ~with_faults nodes =
  if duration_s < 1 then fail "--duration must be >= 1";
  if workers < 1 then fail "--workers must be >= 1";
  Printf.printf "=== Raft Soak Benchmark (%d nodes, %d workers, %ds, faults=%b) ===\n%!"
    (List.length nodes) workers duration_s with_faults;
  let st = { mu = Mutex.create (); writes_ok = 0; writes_503 = 0; reads_ok = 0; reads_503 = 0;
             net_errs = 0; violations = []; write_ms = []; read_ms = [] } in
  let t_start = Unix.gettimeofday () in
  let run_tag = Int64.of_float (t_start *. 1000.0) in
  let deadline = t_start +. float_of_int duration_s in
  let f_th = if with_faults then Some (Thread.create (fun () -> fault_wave ~nodes ~deadline) ()) else None in
  let wts = Array.init workers (fun wid -> Thread.create (fun () -> worker ~run_tag ~nodes ~st ~deadline wid) ()) in
  Array.iter Thread.join wts;
  Option.iter Thread.join f_th;
  let elapsed = max 0.001 (Unix.gettimeofday () -. t_start) in
  if st.violations <> [] then (
    List.iter (Printf.eprintf "  VIOLATION: %s\n%!") (List.rev st.violations);
    fail "soak invariant violation");
  Printf.printf "\nSoak Results (%.2fs):\n" elapsed;
  Printf.printf "  Writes : %d ok (%.1f/s), %d unresolved(503) | p50=%.1fms p95=%.1fms p99=%.1fms\n"
    st.writes_ok (float_of_int st.writes_ok /. elapsed) st.writes_503
    (percentile st.write_ms 0.50) (percentile st.write_ms 0.95) (percentile st.write_ms 0.99);
  Printf.printf "  Reads  : %d ok (%.1f/s), %d unresolved(503) | p50=%.1fms p95=%.1fms p99=%.1fms\n"
    st.reads_ok (float_of_int st.reads_ok /. elapsed) st.reads_503
    (percentile st.read_ms 0.50) (percentile st.read_ms 0.95) (percentile st.read_ms 0.99);
  Printf.printf "  Errors : net_errs=%d violations=0\n\n%!" st.net_errs;
  Unix.sleepf 0.4;
  cmd_verify nodes
