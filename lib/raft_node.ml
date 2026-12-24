(* Live Raft node lifecycle, write proposals, read barriers & HTTP backend. *)

open Raft_core
open Raft_node_apply

type t = Raft_node_apply.t
type full_status = Http_raft.full_status = {
  node_id : Raft_core.node_id;
  role : Raft_core.role;
  leader : Raft_core.node_id option;
  term : Raft_core.term;
  commit : Raft_core.index;
  applied : Raft_core.index;
  wal_first_index : Raft_core.index;
  wal_last_index : Raft_core.index;
  voters : Raft_core.node_id list;
  learners : Raft_core.node_id list;
  peers : Raft_transport.peer list;
  lineage : string;
  committed_lsn : int64;
  record_count : int;
  disk_bytes : int;
  snapshot_index : Raft_core.index;
  leader_changes : int;
  proposals_ok : int;
  proposals_failed : int;
  reads_ok : int;
  reads_failed : int;
  snapshots_exported : int;
  snapshots_installed : int;
  fault_api_enabled : bool;
  faults : Raft_transport.fault_config;
}

let ( let* ) = Result.bind
let with_store = Raft_node_apply.with_store
let store t = with_store t (fun s -> s)

let fault_api_enabled = Raft_node_admin.fault_api_enabled
let get_faults = Raft_node_admin.get_faults
let set_faults = Raft_node_admin.set_faults
let full_status = Raft_node_admin.full_status
let is_draining = Raft_node_admin.is_draining
let drain = Raft_node_admin.drain
let transfer_leader = Raft_node_admin.transfer_leader
let trigger_snapshot = Raft_node_admin.trigger_snapshot
let propose_conf_change = Raft_node_admin.propose_conf_change

let run_loop t =
  let last_tick = ref (Unix.gettimeofday ()) in
  while not t.stop_flag do
    Mutex.lock t.raft_mu;
    if t.faults.paused then (
      Mutex.unlock t.raft_mu;
      Thread.delay 0.01)
    else
      let now = Unix.gettimeofday () in
      if Queue.is_empty t.inbox && now -. !last_tick < t.tick_s && not t.stop_flag then (
        Mutex.unlock t.raft_mu;
        Thread.delay 0.005)
      else (
        while not (Queue.is_empty t.inbox) do
          ignore (Raft_rs.step t.engine (Queue.pop t.inbox))
        done;
        let now2 = Unix.gettimeofday () in
        if now2 -. !last_tick >= t.tick_s then (
          last_tick := now2;
          Raft_rs.tick t.engine);
        process_ready t;
        Mutex.unlock t.raft_mu)
  done;
  Mutex.lock t.raft_mu;
  fail_all_waiters t "raft node stopped";
  Mutex.unlock t.raft_mu

let unresolved_all inputs reason =
  List.map (fun (i : Disk_store.append_input) -> Disk_store.Unresolved { request_id = i.request_id; reason }) inputs

let propose_local t ?(atomic = false) (inputs : Disk_store.append_input list) =
  match inputs with
  | [] -> []
  | (first : Disk_store.append_input) :: _ -> (
      let t0 = Otel.now_ns () and append_sid = Otel.new_span_id t.tracer in
      let finish ok mode status_msg outcomes =
        Otel.record_span t.tracer ~span_id:append_sid ~name:"raft.append" ~kind:2 ~start_ns:t0 ~ok ~status_msg
          ~attrs:[ ("raft.node_id", `Int t.node_id); ("raft.mode", `Str mode);
                   ("raft.batch_size", `Int (Int64.of_int (List.length inputs)));
                   ("recollect.request_id", `Str first.request_id) ] ();
        outcomes
      in
      match Raft_command.encode_batch ~atomic inputs with
      | Error msg -> finish false "encode" msg (List.map (fun _ -> Disk_store.Rejected msg) inputs)
      | Ok payload ->
          let w = { mu = Mutex.create (); cond = Condition.create (); result = None } in
          Mutex.lock t.raft_mu;
          add_write_waiter t first.request_id w;
          let prop_res =
            if t.faults.paused then Error (Proposal_dropped "node paused")
            else Raft_rs.propose t.engine payload
          in
          (match prop_res with
          | Ok () -> process_ready t
          | Error _ -> remove_write_waiter t first.request_id w);
          Mutex.unlock t.raft_mu;
          let bump_prop ok =
            Mutex.lock t.raft_mu;
            if ok then t.proposals_ok <- t.proposals_ok + 1
            else t.proposals_failed <- t.proposals_failed + 1;
            Mutex.unlock t.raft_mu
          in
          (match prop_res with
          | Error (Not_leader { leader_hint = Some lid }) when lid <> t.node_id -> (
              match t.transport with
              | Some tr -> (
                  let tf = Otel.now_ns () in
                  Otel.with_child_span t.tracer ~span_id:append_sid (fun () ->
                    match Raft_transport.forward_append tr ~atomic ~peer_id:lid inputs with
                    | Ok outcomes ->
                        Otel.record_span t.tracer ~name:"raft.forward_append" ~kind:3 ~start_ns:tf ~ok:true
                          ~attrs:[ ("raft.node_id", `Int t.node_id); ("peer.id", `Int lid) ] ();
                        bump_prop true; finish true "forwarded" "" outcomes
                    | Error reason ->
                        Otel.record_span t.tracer ~name:"raft.forward_append" ~kind:3 ~start_ns:tf ~ok:false
                          ~status_msg:reason ~attrs:[ ("raft.node_id", `Int t.node_id); ("peer.id", `Int lid) ] ();
                        bump_prop false; finish false "forwarded" reason (unresolved_all inputs reason)))
              | None -> bump_prop false; finish false "forwarded" "no transport" (unresolved_all inputs "no transport"))
          | Error _ -> bump_prop false; finish false "no_leader" "no leader elected" (unresolved_all inputs "no leader elected")
          | Ok () ->
              let deadline = Unix.gettimeofday () +. t.write_timeout_s in
              let rec wait () =
                Mutex.lock w.mu;
                let res = w.result in
                Mutex.unlock w.mu;
                match res with
                | Some r -> bump_prop true; finish true "leader" "" r
                | None when Unix.gettimeofday () >= deadline ->
                    Mutex.lock t.raft_mu;
                    remove_write_waiter t first.request_id w;
                    t.proposals_failed <- t.proposals_failed + 1;
                    Mutex.unlock t.raft_mu;
                    finish false "leader" "raft commit timeout" (unresolved_all inputs "raft commit timeout")
                | None ->
                    Thread.delay 0.005;
                    wait ()
              in
              wait ()))

let append_batch t ?atomic inputs = propose_local t ?atomic inputs
let append t inp = match append_batch t [ inp ] with [ o ] -> o | _ -> Disk_store.Unresolved { request_id = inp.request_id; reason = "internal raft error" }

let read_barrier t =
  let t0 = Otel.now_ns () in
  let w = { rmu = Mutex.create (); rcond = Condition.create (); read_idx = None; rerr = None } in
  Mutex.lock t.raft_mu;
  t.read_seq <- t.read_seq + 1;
  let ctx = Printf.sprintf "r-%Ld-%d" t.node_id t.read_seq in
  Hashtbl.replace t.read_waiters ctx w;
  let res =
    if t.faults.paused then Error (Proposal_dropped "node paused")
    else Raft_rs.read_index t.engine ~context:ctx
  in
  (match res with Ok () -> process_ready t | Error _ -> Hashtbl.remove t.read_waiters ctx);
  Mutex.unlock t.raft_mu;
  let finish ok err_msg =
    Mutex.lock t.raft_mu;
    if ok then t.reads_ok <- t.reads_ok + 1 else t.reads_failed <- t.reads_failed + 1;
    Mutex.unlock t.raft_mu;
    Otel.record_span t.tracer ~name:"raft.read_barrier" ~start_ns:t0 ~ok ~status_msg:err_msg
      ~attrs:[ ("raft.node_id", `Int t.node_id) ] ();
    if ok then Ok () else Error err_msg
  in
  match res with
  | Error _ -> finish false "raft read barrier unavailable"
  | Ok () ->
      let deadline = Unix.gettimeofday () +. t.read_timeout_s in
      let rec wait () =
        Mutex.lock w.rmu;
        let state = (w.read_idx, w.rerr) in
        Mutex.unlock w.rmu;
        match state with
        | _, Some e -> finish false e
        | Some idx, None ->
            Mutex.lock t.raft_mu;
            let ok = t.applied >= idx in
            Mutex.unlock t.raft_mu;
            if ok then finish true ""
            else if Unix.gettimeofday () >= deadline then finish false "raft read apply timeout"
            else (Thread.delay 0.005; wait ())
        | None, None ->
            if Unix.gettimeofday () >= deadline then (
              Mutex.lock t.raft_mu; Hashtbl.remove t.read_waiters ctx; Mutex.unlock t.raft_mu;
              finish false "raft quorum unavailable for linearizable read")
            else (Thread.delay 0.005; wait ())
      in
      wait ()

let verify t = match read_barrier t with Error e -> Error e | Ok () -> with_store t Disk_store.verify_disk
let status t = Mutex.lock t.raft_mu; let st = Raft_rs.status t.engine in Mutex.unlock t.raft_mu; st
let raft_port t = match t.transport with Some tr -> Raft_transport.bound_port tr | None -> 0

let start ~node_id ~lineage ~stream ~dir ~host ~raft_port ~peers ?max_bytes
    ?max_segment_bytes ?max_retry_entries ?max_hot_segments ?(compact_after = 1000) ?(fault_api_enabled = false)
    ?(tick_ms = 50) ?(election_ticks = 10) ?(heartbeat_ticks = 2)
    ?(write_timeout_ms = 3000) ?(read_timeout_ms = 2000)
    ?peer_sec ?otel_endpoint ?(otel_interval_ms = 5000) () =
  if tick_ms <= 0 || election_ticks <= heartbeat_ticks || heartbeat_ticks <= 0 then
    Error "invalid raft timing parameters (require tick_ms > 0 and election_ticks > heartbeat_ticks > 0)"
  else
  let voters = List.map (fun (p : Raft_transport.peer) -> p.id) peers in
  let* st = Disk_store.open_store ~dir ?max_bytes ~stream ~lineage ?max_segment_bytes ?max_retry_entries ?max_hot_segments () in
  let applied, applied_term = Disk_store.applied_raft_cursor st in
  match Raft_wal.open_wal ~dir:(Filename.concat dir "raft") ~initial_voters:voters () with
  | Error e -> Disk_store.close st; Error e
  | Ok wal ->
      let merged_peers =
        Raft_node_files.merge_startup_peers ~dir ~cli_peers:peers ~conf_state:(Raft_wal.conf_state wal)
      in
      let wal_commit = min (Raft_wal.hard_state wal).commit (Raft_wal.last_index wal) in
      let safe_applied = min applied (max 0L wal_commit) in
      let cfg : config =
        { id = node_id; election_tick = election_ticks; heartbeat_tick = heartbeat_ticks; applied = safe_applied;
          max_size_per_msg = 1024 * 1024; max_inflight_msgs = 256;
          pre_vote = true; check_quorum = true; read_only = Safe }
      in
      (match Raft_rs.create cfg (Raft_wal.log_view wal) with
      | Error _ -> Raft_wal.close wal; Disk_store.close st; Error "raft engine initialization failed"
      | Ok engine ->
          let t =
            { node_id; dir; max_bytes; max_segment_bytes; compact_after; fault_api_enabled;
              tick_s = float_of_int tick_ms /. 1000.0;
              write_timeout_s = float_of_int (max 200 write_timeout_ms) /. 1000.0;
              read_timeout_s = float_of_int (max 200 read_timeout_ms) /. 1000.0;
              store_mu = Mutex.create (); store = st; wal; raft_mu = Mutex.create (); engine;
              transport = None; faults = Raft_transport.default_faults; inbox = Queue.create ();
              write_waiters = Hashtbl.create 32; read_waiters = Hashtbl.create 32;
              conf_waiters = Hashtbl.create 8; applied; applied_term;
              last_leader = None; leader_changes = 0; proposals_ok = 0; proposals_failed = 0;
              reads_ok = 0; reads_failed = 0; snapshots_exported = 0; snapshots_installed = 0;
              last_manifest = Raft_node_files.load_manifest_file dir;
              manifests = Hashtbl.create 16; manifest_order = Queue.create ();
              read_seq = 0; conf_seq = 0; stop_flag = false;
              tracer = Otel.create_tracer ~resource_attrs:(Http_raft_otel.raft_resource_attrs ~node_id ~lineage) ();
              otel_exporter = None }
          in
          Option.iter
            (Raft_node_files.remember_manifest ~manifests:t.manifests ~order:t.manifest_order)
            t.last_manifest;
          let handlers : Raft_transport.handlers =
            {
              on_message = (fun m -> Mutex.lock t.raft_mu; Queue.push m t.inbox; Mutex.unlock t.raft_mu);
              on_manifest_req =
                (fun ~digest ->
                  match (if digest <> "" then Hashtbl.find_opt t.manifests digest else None) with
                  | Some m -> Ok m
                  | None -> (
                      match t.last_manifest with
                      | Some m when digest = "" || m.manifest_digest = digest -> Ok m
                      | _ ->
                          let cs = Raft_wal.conf_state t.wal in
                          with_store t (fun s ->
                              Result.map fst
                                (Raft_snapshot.export_manifest ~dir:t.dir s ~raft_index:t.applied
                                   ~raft_term:t.applied_term ~conf_state:cs))));
              on_chunk_req =
                (fun ~segment ~offset ~length ->
                  Raft_snapshot.read_segment_chunk ~dir:t.dir ~segment ~offset ~length);
              on_forward_append = (fun ?atomic inputs -> append_batch t ?atomic inputs);
            }
          in
          (match Raft_transport.start ~self_id:node_id ~host ~port:raft_port ~peers:merged_peers ?peer_sec ~handlers () with
          | Error e -> Raft_wal.close wal; Disk_store.close st; Error e
          | Ok tr ->
              t.transport <- Some tr;
              ignore (Thread.create (fun () -> run_loop t) ());
              (match otel_endpoint with
              | Some ep when String.trim ep <> "" -> (
                  match Otel.start_exporter ~endpoint:ep ~interval_ms:otel_interval_ms ~tracer:t.tracer
                          ~metrics_fn:(fun () -> Http_raft_otel.raft_metrics_json (full_status t)) with
                  | Ok exp -> t.otel_exporter <- Some exp; Ok t
                  | Error e ->
                      t.stop_flag <- true; Raft_transport.stop tr; Thread.delay 0.06;
                      Raft_wal.close t.wal; with_store t Disk_store.close; Error e)
              | _ -> Ok t)))

let stop t =
  Raft_node_admin.clear_draining t;
  Option.iter Otel.stop_exporter t.otel_exporter;
  t.stop_flag <- true; Option.iter Raft_transport.stop t.transport;
  Thread.delay 0.06; Raft_wal.close t.wal; with_store t Disk_store.close

let backend t : Http_types.backend =
  { append = append t; append_batch = append_batch t; verify = (fun () -> verify t);
    read_barrier = (fun () -> read_barrier t); require_request_id = true;
    with_store = (fun f -> with_store t f);
    raft_admin = Raft_node_admin.admin_handler ~ready_check:(fun () -> read_barrier t) t }
