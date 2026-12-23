(* Raft_node ready-processing, deterministic apply, snapshot install & compaction. *)

open Raft_core
open Raft_node_files

type write_waiter = {
  mu : Mutex.t;
  cond : Condition.t;
  mutable result : Disk_store.append_outcome list option;
}

type read_waiter = {
  rmu : Mutex.t;
  rcond : Condition.t;
  mutable read_idx : index option;
  mutable rerr : string option;
}

type conf_waiter = {
  cmu : Mutex.t;
  ccond : Condition.t;
  mutable cresult : (conf_state, string) result option;
}

type t = {
  node_id : node_id;
  dir : string;
  max_bytes : int option;
  max_segment_bytes : int option;
  compact_after : int;
  fault_api_enabled : bool;
  tick_s : float;
  write_timeout_s : float;
  read_timeout_s : float;
  store_mu : Mutex.t;
  mutable store : Disk_store.t;
  wal : Raft_wal.t;
  raft_mu : Mutex.t;
  engine : Raft_rs.t;
  mutable transport : Raft_transport.t option;
  mutable faults : Raft_transport.fault_config;
  inbox : message Queue.t;
  write_waiters : (string, write_waiter list) Hashtbl.t;
  read_waiters : (string, read_waiter) Hashtbl.t;
  conf_waiters : (int, conf_waiter) Hashtbl.t;
  mutable applied : index;
  mutable applied_term : term;
  mutable last_leader : node_id option;
  mutable leader_changes : int;
  mutable proposals_ok : int;
  mutable proposals_failed : int;
  mutable reads_ok : int;
  mutable reads_failed : int;
  mutable snapshots_exported : int;
  mutable snapshots_installed : int;
  mutable last_manifest : Raft_snapshot.manifest option;
  manifests : (string, Raft_snapshot.manifest) Hashtbl.t;
  manifest_order : string Queue.t;
  mutable read_seq : int;
  mutable conf_seq : int;
  mutable stop_flag : bool;
  tracer : Otel.tracer;
  mutable otel_exporter : Otel.exporter option;
}

let with_store t f =
  Mutex.lock t.store_mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.store_mu) (fun () -> f t.store)

let encode_peer_context = Raft_node_files.encode_peer_context
let parse_peer_context = Raft_node_files.parse_peer_context

let add_write_waiter t key w =
  Hashtbl.replace t.write_waiters key (w :: Option.value (Hashtbl.find_opt t.write_waiters key) ~default:[])

let remove_write_waiter t key w =
  match Hashtbl.find_opt t.write_waiters key with
  | None -> ()
  | Some ws ->
      match List.filter (fun x -> x != w) ws with
      | [] -> Hashtbl.remove t.write_waiters key | rest -> Hashtbl.replace t.write_waiters key rest

let wake_write t key outcomes =
  Option.iter (fun ws ->
      Hashtbl.remove t.write_waiters key;
      List.iter (fun w -> Mutex.lock w.mu; w.result <- Some outcomes; Condition.broadcast w.cond; Mutex.unlock w.mu) ws)
    (Hashtbl.find_opt t.write_waiters key)

let wake_conf_waiters t res =
  Hashtbl.iter
    (fun _ w ->
      Mutex.lock w.cmu;
      if w.cresult = None then (w.cresult <- Some res; Condition.broadcast w.ccond);
      Mutex.unlock w.cmu)
    t.conf_waiters;
  Hashtbl.clear t.conf_waiters

let fail_all_waiters t reason =
  Hashtbl.iter
    (fun req_id ws ->
      List.iter
        (fun w ->
          Mutex.lock w.mu;
          if w.result = None then (
            w.result <- Some [ Disk_store.Unresolved { request_id = req_id; reason } ];
            Condition.broadcast w.cond);
          Mutex.unlock w.mu)
        ws)
    t.write_waiters;
  Hashtbl.clear t.write_waiters;
  Hashtbl.iter
    (fun _ w ->
      Mutex.lock w.rmu;
      if w.read_idx = None && w.rerr = None then (w.rerr <- Some reason; Condition.broadcast w.rcond);
      Mutex.unlock w.rmu)
    t.read_waiters;
  Hashtbl.clear t.read_waiters;
  wake_conf_waiters t (Error reason)

let check_read_waiters t =
  let done_keys = ref [] in
  Hashtbl.iter
    (fun ctx w ->
      Mutex.lock w.rmu;
      (match w.read_idx with
      | Some idx when t.applied >= idx -> done_keys := ctx :: !done_keys; Condition.broadcast w.rcond
      | _ -> ());
      Mutex.unlock w.rmu)
    t.read_waiters;
  List.iter (Hashtbl.remove t.read_waiters) !done_keys

let export_and_compact t =
  let cs = Raft_wal.conf_state t.wal in
  match
    with_store t (fun s ->
        Raft_snapshot.export_manifest ~dir:t.dir s ~raft_index:t.applied
          ~raft_term:t.applied_term ~conf_state:cs)
  with
  | Error e -> Error e
  | Ok (manifest, meta) ->
      save_manifest_file t.dir manifest;
      t.last_manifest <- Some manifest;
      remember_manifest ~manifests:t.manifests ~order:t.manifest_order manifest;
      t.snapshots_exported <- t.snapshots_exported + 1;
      Result.map (fun () -> meta) (Raft_wal.compact t.wal ~snapshot:meta)

let maybe_compact t =
  let first = Raft_wal.first_index t.wal in
  if t.compact_after > 0 && Int64.to_int (Int64.sub t.applied first) >= t.compact_after then
    ignore (export_and_compact t)

let install_snapshot t (meta : snapshot_meta) leader_opt =
  let t0 = Otel.now_ns () in
  let ok =
  match (t.transport, leader_opt) with
  | Some tr, Some peer_id ->
      let rec fetch n =
        match Raft_transport.fetch_manifest tr ~peer_id ~digest:meta.manifest_digest with
        | Ok m when m.manifest_digest = meta.manifest_digest -> Ok m
        | _ when n > 1 -> Thread.delay 0.05; fetch (n - 1)
        | _ -> Error ()
      in
      (match fetch 3 with
      | Error () -> false
      | Ok manifest ->
          with_store t (fun s ->
              match
                Raft_snapshot.install_from_chunks ~dir:t.dir ?max_bytes:t.max_bytes
                  ?max_segment_bytes:t.max_segment_bytes ~store:s ~manifest ~chunk_size:65536
                  ~fetch_chunk:(Raft_transport.fetch_chunk tr ~peer_id) ()
              with
              | Error _ -> false
              | Ok (reopened, _) ->
                  save_manifest_file t.dir manifest;
                  t.last_manifest <- Some manifest;
                  remember_manifest ~manifests:t.manifests ~order:t.manifest_order manifest;
                  t.store <- reopened;
                  t.applied <- meta.index;
                  t.applied_term <- meta.term;
                  t.snapshots_installed <- t.snapshots_installed + 1;
                  true))
  | _ -> false
  in
  Otel.record_span t.tracer ~name:"raft.install_snapshot" ~start_ns:t0 ~ok
    ~attrs:[ ("raft.node_id", `Int t.node_id); ("raft.snapshot.index", `Int meta.index) ] ();
  ok

let apply_transport_conf_change t (cc : conf_change) =
  match t.transport with
  | None -> ()
  | Some tr ->
      let ep = parse_peer_context cc.context in
      List.iter
        (function
          | Add_learner id | Add_voter id ->
              Option.iter (fun (host, port) -> Raft_transport.add_peer tr { id; host; port }) ep
          | Remove_node id -> Raft_transport.remove_peer tr id)
        cc.changes;
      save_peers_file t.dir (Raft_transport.list_peers tr)

let apply_entry t (e : entry) =
  if e.index > t.applied then
    match e.kind with
    | Normal raw -> (
        match Raft_command.decode_batch_full raw with
        | Error _ ->
            ignore (with_store t (fun s -> Disk_store.apply_raft_batch s ~raft_index:e.index ~raft_term:e.term []));
            t.applied <- e.index;
            t.applied_term <- e.term
        | Ok (atomic, inputs) ->
            let outcomes =
              with_store t (fun s ->
                  Disk_store.apply_raft_batch s ~atomic ~raft_index:e.index ~raft_term:e.term inputs)
            in
            t.applied <- e.index;
            t.applied_term <- e.term;
            (match inputs with
            | (first : Disk_store.append_input) :: _ -> wake_write t first.request_id outcomes
            | [] -> ()))
    | Conf_change cc -> (
        match Raft_rs.apply_conf_change t.engine cc with
        | Ok cs ->
            apply_transport_conf_change t cc;
            ignore
              (Raft_wal.persist t.wal ~hard_state:None ~entries:[] ~snapshot:None
                 ~conf_state:(Some cs) ~sync:true);
            ignore (with_store t (fun s -> Disk_store.apply_raft_batch s ~raft_index:e.index ~raft_term:e.term []));
            t.applied <- e.index;
            t.applied_term <- e.term;
            if Raft_wal.first_index t.wal > 1L then ignore (export_and_compact t);
            wake_conf_waiters t (Ok cs)
        | Error _ -> wake_conf_waiters t (Error "conf change apply failed"))

let send_all t msgs =
  Option.iter
    (fun tr ->
      List.iter
        (fun (m : message) ->
          Raft_transport.send_message tr m;
          match m.kind with
          | Install_snapshot _ -> Raft_rs.report_snapshot t.engine ~to_node:m.to_node ~ok:true
          | _ -> ())
        msgs)
    t.transport

let process_ready t =
  let rec loop () =
    if Raft_rs.has_ready t.engine then (
      let rd = Raft_rs.ready t.engine in
      (match rd.soft_state with
      | Some ss when ss.leader <> t.last_leader ->
          t.last_leader <- ss.leader;
          if ss.leader <> None then t.leader_changes <- t.leader_changes + 1
      | _ -> ());
      send_all t rd.messages;
      let snap_ok =
        match rd.snapshot with
        | None -> true
        | Some meta ->
            let lid =
              match rd.soft_state with
              | Some ss when ss.leader <> None -> ss.leader
              | _ -> (Raft_rs.status t.engine).leader
            in
            install_snapshot t meta lid
      in
      let snap_for_wal = if snap_ok then rd.snapshot else None in
      let last_idx, last_term =
        match
          Raft_wal.persist t.wal ~hard_state:rd.hard_state ~entries:rd.entries
            ~snapshot:snap_for_wal ~conf_state:None ~sync:rd.must_sync
        with
        | Ok pair -> pair
        | Error msg -> failwith ("raft WAL persist failed: " ^ msg)
      in
      send_all t rd.persisted_messages;
      List.iter (apply_entry t) rd.committed_entries;
      List.iter
        (fun (rs : read_state) ->
          match Hashtbl.find_opt t.read_waiters rs.context with
          | None -> ()
          | Some w ->
              Mutex.lock w.rmu;
              w.read_idx <- Some rs.index;
              if t.applied >= rs.index then Condition.broadcast w.rcond;
              Mutex.unlock w.rmu)
        rd.read_states;
      check_read_waiters t;
      maybe_compact t;
      Raft_rs.advance t.engine
        { persisted_index = last_idx; persisted_term = last_term; applied_index = t.applied };
      loop ())
  in
  loop ()
