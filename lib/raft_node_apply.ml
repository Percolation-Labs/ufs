(* Raft_node ready-processing, deterministic apply, snapshot install & compaction. *)

open Raft_core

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
  store_mu : Mutex.t;
  mutable store : Disk_store.t;
  wal : Raft_wal.t;
  raft_mu : Mutex.t;
  engine : Raft_rs.t;
  mutable transport : Raft_transport.t option;
  mutable faults : Raft_transport.fault_config;
  inbox : message Queue.t;
  write_waiters : (string, write_waiter) Hashtbl.t;
  read_waiters : (string, read_waiter) Hashtbl.t;
  conf_waiters : (int, conf_waiter) Hashtbl.t;
  mutable applied : index;
  mutable applied_term : term;
  mutable last_manifest : Raft_snapshot.manifest option;
  manifests : (string, Raft_snapshot.manifest) Hashtbl.t;
  mutable read_seq : int;
  mutable conf_seq : int;
  mutable stop_flag : bool;
}

let with_store t f =
  Mutex.lock t.store_mu;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.store_mu) (fun () -> f t.store)

let encode_peer_context ~host ~raft_port =
  match (host, raft_port) with
  | Some h, Some p when String.trim h <> "" && p > 0 && p <= 65535 ->
      Printf.sprintf "%s:%d" (String.trim h) p
  | _ -> ""

let parse_peer_context ctx =
  if ctx = "" then None
  else
    match String.rindex_opt ctx ':' with
    | None -> None
    | Some idx ->
        let host = String.sub ctx 0 idx in
        let port_s = String.sub ctx (idx + 1) (String.length ctx - idx - 1) in
        (match int_of_string_opt port_s with
        | Some port when host <> "" && port > 0 && port <= 65535 -> Some (host, port)
        | _ -> None)

let wake_write t key outcomes =
  match Hashtbl.find_opt t.write_waiters key with
  | None -> ()
  | Some w ->
      Hashtbl.remove t.write_waiters key;
      Mutex.lock w.mu;
      w.result <- Some outcomes;
      Condition.broadcast w.cond;
      Mutex.unlock w.mu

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
    (fun req_id w ->
      Mutex.lock w.mu;
      if w.result = None then (
        w.result <- Some [ Disk_store.Unresolved { request_id = req_id; reason } ];
        Condition.broadcast w.cond);
      Mutex.unlock w.mu)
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

let save_manifest_file dir (m : Raft_snapshot.manifest) =
  let path = Filename.concat (Filename.concat dir "raft") "snapshot_manifest.rcl" in
  let tmp = path ^ ".tmp" in
  let raw = Raft_snapshot.encode_manifest m in
  try
    let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
        Disk_io.write_all fd (Bytes.unsafe_of_string raw) 0 (String.length raw);
        Disk_io.fsync_fd fd);
    Unix.rename tmp path;
    Disk_io.fsync_dir (Filename.concat dir "raft")
  with Unix.Unix_error _ -> (try Unix.unlink tmp with Unix.Unix_error _ -> ())

let load_manifest_file dir =
  let path = Filename.concat (Filename.concat dir "raft") "snapshot_manifest.rcl" in
  if not (Sys.file_exists path) then None
  else
    try
      let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
      let raw =
        Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
            let sz = (Unix.fstat fd).Unix.st_size in
            let b = Bytes.create sz in
            if Disk_io.read_exact_fd fd b 0 sz then Bytes.unsafe_to_string b else "")
      in
      match Raft_snapshot.decode_manifest raw with Ok m -> Some m | Error _ -> None
    with Unix.Unix_error _ -> None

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
      Hashtbl.replace t.manifests manifest.manifest_digest manifest;
      Result.map (fun () -> meta) (Raft_wal.compact t.wal ~snapshot:meta)

let maybe_compact t =
  let first = Raft_wal.first_index t.wal in
  if t.compact_after > 0 && Int64.to_int (Int64.sub t.applied first) >= t.compact_after then
    ignore (export_and_compact t)

let install_snapshot t (meta : snapshot_meta) leader_opt =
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
                  Hashtbl.replace t.manifests manifest.manifest_digest manifest;
                  t.store <- reopened;
                  t.applied <- meta.index;
                  t.applied_term <- meta.term;
                  true))
  | _ -> false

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
        cc.changes

let apply_entry t (e : entry) =
  if e.index > t.applied then
    match e.kind with
    | Normal raw -> (
        match Raft_command.decode_batch raw with
        | Error _ ->
            ignore (with_store t (fun s -> Disk_store.apply_raft_batch s ~raft_index:e.index ~raft_term:e.term []));
            t.applied <- e.index;
            t.applied_term <- e.term
        | Ok inputs ->
            let outcomes =
              with_store t (fun s ->
                  Disk_store.apply_raft_batch s ~raft_index:e.index ~raft_term:e.term inputs)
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
