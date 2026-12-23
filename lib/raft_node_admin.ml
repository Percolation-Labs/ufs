(* Raft node control operations: status, leader transfer, drain, snapshot, membership & faults. *)

open Raft_core
open Raft_node_apply

let drain_mu = Mutex.create ()
let draining_nodes : Raft_node_apply.t list ref = ref []

let is_draining t =
  Mutex.lock drain_mu;
  let d = List.exists (fun x -> x == t) !draining_nodes in
  Mutex.unlock drain_mu;
  d

let set_draining t =
  Mutex.lock drain_mu;
  if not (List.exists (fun x -> x == t) !draining_nodes) then
    draining_nodes := t :: !draining_nodes;
  Mutex.unlock drain_mu

let clear_draining t =
  Mutex.lock drain_mu;
  draining_nodes := List.filter (fun x -> x != t) !draining_nodes;
  Mutex.unlock drain_mu

let fault_api_enabled t = t.fault_api_enabled

let get_faults t =
  Mutex.lock t.raft_mu;
  let f = t.faults in
  Mutex.unlock t.raft_mu;
  f

let set_faults t cfg =
  if not t.fault_api_enabled then Error "fault API disabled"
  else (
    Mutex.lock t.raft_mu;
    t.faults <- cfg;
    Option.iter (fun tr -> Raft_transport.set_faults tr cfg) t.transport;
    Mutex.unlock t.raft_mu;
    Ok cfg)

let full_status t : Http_raft.full_status =
  Mutex.lock t.raft_mu;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock t.raft_mu)
    (fun () ->
      let st = Raft_rs.status t.engine in
      let cs = Raft_wal.conf_state t.wal in
      let snap_idx = match Raft_wal.snapshot_meta t.wal with Some s -> s.index | None -> 0L in
      let ds = with_store t Disk_store.stats in
      let peers = match t.transport with Some tr -> Raft_transport.list_peers tr | None -> [] in
      {
        Http_raft.node_id = st.id;
        role = st.role;
        leader = st.leader;
        term = st.term;
        commit = st.commit;
        applied = t.applied;
        wal_first_index = Raft_wal.first_index t.wal;
        wal_last_index = Raft_wal.last_index t.wal;
        voters = cs.voters;
        learners = cs.learners;
        peers;
        lineage = ds.lineage;
        committed_lsn = ds.committed_lsn;
        record_count = ds.record_count;
        disk_bytes = ds.disk_bytes;
        snapshot_index = snap_idx;
        leader_changes = t.leader_changes;
        proposals_ok = t.proposals_ok;
        proposals_failed = t.proposals_failed;
        reads_ok = t.reads_ok;
        reads_failed = t.reads_failed;
        snapshots_exported = t.snapshots_exported;
        snapshots_installed = t.snapshots_installed;
        fault_api_enabled = t.fault_api_enabled;
        faults = t.faults;
      })

let transfer_leader t ~target_id =
  let t0 = Otel.now_ns () in
  let res =
    if target_id <= 0L then Error "target_id must be positive"
    else (
      Mutex.lock t.raft_mu;
      let r =
        if t.faults.paused then Error "node is paused"
        else if (Raft_rs.status t.engine).role <> Leader then Error "not leader"
        else (
          Raft_rs.transfer_leader t.engine ~transferee:target_id;
          process_ready t;
          Ok ())
      in
      Mutex.unlock t.raft_mu;
      r)
  in
  Otel.record_span t.tracer ~name:"raft.transfer_leader" ~start_ns:t0 ~ok:(Result.is_ok res)
    ~status_msg:(match res with Ok () -> "" | Error e -> e)
    ~attrs:[ ("raft.node_id", `Int t.node_id); ("raft.target_id", `Int target_id) ] ();
  res

let trigger_snapshot t =
  let t0 = Otel.now_ns () in
  Mutex.lock t.raft_mu;
  let res =
    match export_and_compact t with
    | Error e -> Error e
    | Ok meta ->
        let last_idx = Raft_wal.last_index t.wal in
        Raft_rs.advance t.engine
          { persisted_index = last_idx; persisted_term = t.applied_term; applied_index = t.applied };
        Ok meta
  in
  Mutex.unlock t.raft_mu;
  Otel.record_span t.tracer ~name:"raft.snapshot" ~start_ns:t0 ~ok:(Result.is_ok res)
    ~status_msg:(match res with Ok _ -> "" | Error e -> e)
    ~attrs:[ ("raft.node_id", `Int t.node_id) ] ();
  res

let propose_conf_change t ~action ~node_id ~host ~raft_port =
  if node_id <= 0L then Error "node_id must be positive"
  else
    let change =
      match action with
      | `Add_learner -> Add_learner node_id
      | `Add_voter -> Add_voter node_id
      | `Remove_node -> Remove_node node_id
    in
    let cc = { changes = [ change ]; transition = Auto; context = encode_peer_context ~host ~raft_port } in
    let w = { cmu = Mutex.create (); ccond = Condition.create (); cresult = None } in
    Mutex.lock t.raft_mu;
    t.conf_seq <- t.conf_seq + 1;
    let seq = t.conf_seq in
    let prop_res =
      if t.faults.paused then Error "node is paused"
      else
        match Raft_rs.propose_conf_change t.engine cc with
        | Ok () ->
            Hashtbl.replace t.conf_waiters seq w;
            process_ready t;
            Ok ()
        | Error (Not_leader _) -> Error "not leader"
        | Error Conf_change_in_progress -> Error "conf change in progress"
        | Error (Proposal_dropped s | Step_rejected s | Invalid_config s) -> Error s
        | Error (Storage_failed _) -> Error "storage failed"
    in
    Mutex.unlock t.raft_mu;
    match prop_res with
    | Error e -> Error e
    | Ok () ->
        let deadline = Unix.gettimeofday () +. t.write_timeout_s in
        let rec wait () =
          Mutex.lock w.cmu;
          let r = w.cresult in
          Mutex.unlock w.cmu;
          match r with
          | Some res -> res
          | None when Unix.gettimeofday () >= deadline ->
              Mutex.lock t.raft_mu;
              Hashtbl.remove t.conf_waiters seq;
              Mutex.unlock t.raft_mu;
              Error "raft conf change timeout"
          | None ->
              Thread.delay 0.005;
              wait ()
        in
        wait ()

let drain ?(timeout_ms = 1500) t =
  let t0 = Otel.now_ns () in
  set_draining t;
  Mutex.lock t.raft_mu;
  let st = Raft_rs.status t.engine in
  let cs = Raft_wal.conf_state t.wal in
  let paused = t.faults.paused in
  let blocked = t.faults.blocked_peers in
  let peer_ids =
    match t.transport with
    | Some tr -> List.map (fun (p : Raft_transport.peer) -> p.id) (Raft_transport.list_peers tr)
    | None -> []
  in
  Mutex.unlock t.raft_mu;
  let current_status () =
    Mutex.lock t.raft_mu;
    let s = Raft_rs.status t.engine and stopped = t.stop_flag in
    Mutex.unlock t.raft_mu;
    (s, stopped)
  in
  let res =
    if st.role <> Leader then Ok st.leader
    else if paused then Error "node is paused"
    else
      let others = List.filter (fun id -> id <> t.node_id) cs.voters in
      match others with
      | [] -> Ok None
      | _ ->
          let unblocked = List.filter (fun id -> not (List.mem id blocked)) others in
          let pool = if unblocked <> [] then unblocked else others in
          let known, unknown = List.partition (fun id -> List.mem id peer_ids) pool in
          let candidates = known @ unknown in
          if timeout_ms <= 0 then (
            ignore (transfer_leader t ~target_id:(List.hd candidates));
            Ok None)
          else
            let timeout_s = float_of_int timeout_ms /. 1000.0 in
            let deadline = Unix.gettimeofday () +. timeout_s in
            let slice_s = max 0.15 (timeout_s /. float_of_int (List.length candidates)) in
            let rec try_candidates = function
              | [] ->
                  let s, _ = current_status () in
                  if s.role <> Leader then Ok s.leader else Error "drain leader transfer timeout"
              | target :: rest -> (
                  match transfer_leader t ~target_id:target with
                  | Error "not leader" ->
                      let s, _ = current_status () in
                      Ok s.leader
                  | Error e -> Error e
                  | Ok () ->
                      let sub_deadline = min deadline (Unix.gettimeofday () +. slice_s) in
                      let rec poll () =
                        let s, stopped = current_status () in
                        if s.role <> Leader && s.leader <> None && s.leader <> Some t.node_id then
                          Ok s.leader
                        else if stopped then
                          if s.role <> Leader then Ok s.leader else Error "raft node stopped"
                        else if Unix.gettimeofday () >= deadline then
                          if s.role <> Leader then Ok s.leader
                          else Error "drain leader transfer timeout"
                        else if Unix.gettimeofday () >= sub_deadline && rest <> [] then
                          if s.role <> Leader then (Thread.delay 0.015; poll ())
                          else try_candidates rest
                        else (Thread.delay 0.015; poll ())
                      in
                      poll ())
            in
            try_candidates candidates
  in
  Otel.record_span t.tracer ~name:"raft.drain" ~start_ns:t0 ~ok:(Result.is_ok res)
    ~status_msg:(match res with Ok _ -> "" | Error e -> e)
    ~attrs:[ ("raft.node_id", `Int t.node_id) ] ();
  res

let admin_handler ~ready_check t =
  let ops : Http_raft.ops =
    {
      full_status = (fun () -> full_status t);
      ready_check = (fun () -> if is_draining t then Error "node is draining" else ready_check ());
      otel_traces = (fun () -> Otel.recent_traces_json t.tracer);
      transfer_leader = transfer_leader t;
      drain = (fun ?timeout_ms () -> drain ?timeout_ms t);
      trigger_snapshot = (fun () -> trigger_snapshot t);
      propose_conf_change = propose_conf_change t;
      set_faults = set_faults t;
      get_faults = (fun () -> get_faults t);
      fault_api_enabled = (fun () -> fault_api_enabled t);
    }
  in
  Http_raft.handle ops
