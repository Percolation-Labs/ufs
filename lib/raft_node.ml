(* Live Raft node lifecycle, write proposals, read barriers and HTTP backend. *)

open Raft_core
open Raft_node_apply

type t = Raft_node_apply.t

let ( let* ) = Result.bind
let with_store = Raft_node_apply.with_store
let store t = with_store t (fun s -> s)

let run_loop t =
  let last_tick = ref (Unix.gettimeofday ()) in
  while not t.stop_flag do
    let now = Unix.gettimeofday () in
    Mutex.lock t.raft_mu;
    if Queue.is_empty t.inbox && now -. !last_tick < 0.05 && not t.stop_flag then (
      Mutex.unlock t.raft_mu;
      Thread.delay 0.005)
    else (
      while not (Queue.is_empty t.inbox) do
        ignore (Raft_rs.step t.engine (Queue.pop t.inbox))
      done;
      let now2 = Unix.gettimeofday () in
      if now2 -. !last_tick >= 0.05 then (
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

let propose_local t (inputs : Disk_store.append_input list) =
  match inputs with
  | [] -> []
  | (first : Disk_store.append_input) :: _ -> (
      match Raft_command.encode_batch inputs with
      | Error msg -> List.map (fun _ -> Disk_store.Rejected msg) inputs
      | Ok payload ->
          let w = { mu = Mutex.create (); cond = Condition.create (); result = None } in
          Mutex.lock t.raft_mu;
          Hashtbl.replace t.write_waiters first.request_id w;
          let prop_res = Raft_rs.propose t.engine payload in
          (match prop_res with
          | Ok () -> process_ready t
          | Error _ -> Hashtbl.remove t.write_waiters first.request_id);
          Mutex.unlock t.raft_mu;
          (match prop_res with
          | Error (Not_leader { leader_hint = Some lid }) when lid <> t.node_id -> (
              match t.transport with
              | Some tr -> (
                  match Raft_transport.forward_append tr ~peer_id:lid inputs with
                  | Ok outcomes -> outcomes
                  | Error reason -> unresolved_all inputs reason)
              | None -> unresolved_all inputs "no transport")
          | Error _ -> unresolved_all inputs "no leader elected"
          | Ok () ->
              let deadline = Unix.gettimeofday () +. 3.0 in
              let rec wait () =
                Mutex.lock w.mu;
                match w.result with
                | Some res ->
                    Mutex.unlock w.mu;
                    res
                | None ->
                    Mutex.unlock w.mu;
                    if Unix.gettimeofday () >= deadline then (
                      Mutex.lock t.raft_mu;
                      Hashtbl.remove t.write_waiters first.request_id;
                      Mutex.unlock t.raft_mu;
                      unresolved_all inputs "raft commit timeout")
                    else (
                      Thread.delay 0.005;
                      wait ())
              in
              wait ()))

let append_batch t inputs = propose_local t inputs

let append t inp =
  match append_batch t [ inp ] with
  | [ o ] -> o
  | _ -> Disk_store.Unresolved { request_id = inp.request_id; reason = "internal raft error" }

let read_barrier t =
  let w = { rmu = Mutex.create (); rcond = Condition.create (); read_idx = None; rerr = None } in
  Mutex.lock t.raft_mu;
  t.read_seq <- t.read_seq + 1;
  let ctx = Printf.sprintf "r-%Ld-%d" t.node_id t.read_seq in
  Hashtbl.replace t.read_waiters ctx w;
  let res = Raft_rs.read_index t.engine ~context:ctx in
  (match res with Ok () -> process_ready t | Error _ -> Hashtbl.remove t.read_waiters ctx);
  Mutex.unlock t.raft_mu;
  match res with
  | Error _ -> Error "raft read barrier unavailable"
  | Ok () ->
      let deadline = Unix.gettimeofday () +. 2.0 in
      let rec wait () =
        Mutex.lock w.rmu;
        let state = (w.read_idx, w.rerr) in
        Mutex.unlock w.rmu;
        match state with
        | _, Some e -> Error e
        | Some idx, None ->
            Mutex.lock t.raft_mu;
            let ok = t.applied >= idx in
            Mutex.unlock t.raft_mu;
            if ok then Ok ()
            else if Unix.gettimeofday () >= deadline then Error "raft read apply timeout"
            else (Thread.delay 0.005; wait ())
        | None, None ->
            if Unix.gettimeofday () >= deadline then (
              Mutex.lock t.raft_mu;
              Hashtbl.remove t.read_waiters ctx;
              Mutex.unlock t.raft_mu;
              Error "raft quorum unavailable for linearizable read")
            else (Thread.delay 0.005; wait ())
      in
      wait ()

let verify t =
  match read_barrier t with Error e -> Error e | Ok () -> with_store t Disk_store.verify_disk

let status t =
  Mutex.lock t.raft_mu;
  let st = Raft_rs.status t.engine in
  Mutex.unlock t.raft_mu;
  st

let raft_port t = match t.transport with Some tr -> Raft_transport.bound_port tr | None -> 0

let start ~node_id ~lineage ~stream ~dir ~host ~raft_port ~peers ?max_bytes
    ?max_segment_bytes ?(compact_after = 1000) () =
  let voters = List.map (fun (p : Raft_transport.peer) -> p.id) peers in
  let* st = Disk_store.open_store ~dir ?max_bytes ~stream ~lineage ?max_segment_bytes () in
  let applied, applied_term = Disk_store.applied_raft_cursor st in
  match Raft_wal.open_wal ~dir:(Filename.concat dir "raft") ~initial_voters:voters () with
  | Error e ->
      Disk_store.close st;
      Error e
  | Ok wal ->
      let cfg : config =
        {
          id = node_id;
          election_tick = 10;
          heartbeat_tick = 2;
          applied;
          max_size_per_msg = 1024 * 1024;
          max_inflight_msgs = 256;
          pre_vote = true;
          check_quorum = true;
          read_only = Safe;
        }
      in
      (match Raft_rs.create cfg (Raft_wal.log_view wal) with
      | Error _ ->
          Raft_wal.close wal;
          Disk_store.close st;
          Error "raft engine initialization failed"
      | Ok engine ->
          let t =
            {
              node_id;
              dir;
              max_bytes;
              max_segment_bytes;
              compact_after;
              store_mu = Mutex.create ();
              store = st;
              wal;
              raft_mu = Mutex.create ();
              engine;
              transport = None;
              inbox = Queue.create ();
              write_waiters = Hashtbl.create 32;
              read_waiters = Hashtbl.create 32;
              applied;
              applied_term;
              last_manifest = load_manifest_file dir;
              read_seq = 0;
              stop_flag = false;
            }
          in
          let handlers : Raft_transport.handlers =
            {
              on_message =
                (fun m ->
                  Mutex.lock t.raft_mu;
                  Queue.push m t.inbox;
                  Mutex.unlock t.raft_mu);
              on_manifest_req =
                (fun () ->
                  match t.last_manifest with
                  | Some m -> Ok m
                  | None ->
                      let cs = Raft_wal.conf_state t.wal in
                      with_store t (fun s ->
                          match
                            Raft_snapshot.export_manifest ~dir:t.dir s ~raft_index:t.applied
                              ~raft_term:t.applied_term ~conf_state:cs
                          with
                          | Ok (m, _) -> Ok m
                          | Error e -> Error e));
              on_chunk_req =
                (fun ~segment ~offset ~length ->
                  Raft_snapshot.read_segment_chunk ~dir:t.dir ~segment ~offset ~length);
              on_forward_append = (fun inputs -> append_batch t inputs);
            }
          in
          (match Raft_transport.start ~self_id:node_id ~host ~port:raft_port ~peers ~handlers with
          | Error e ->
              Raft_wal.close wal;
              Disk_store.close st;
              Error e
          | Ok tr ->
              t.transport <- Some tr;
              ignore (Thread.create (fun () -> run_loop t) ());
              Ok t))

let stop t =
  t.stop_flag <- true;
  (match t.transport with Some tr -> Raft_transport.stop tr | None -> ());
  Thread.delay 0.06;
  Raft_wal.close t.wal;
  with_store t Disk_store.close

let backend t : Http_types.backend =
  {
    append = append t;
    append_batch = append_batch t;
    verify = (fun () -> verify t);
    read_barrier = (fun () -> read_barrier t);
    require_request_id = true;
    with_store = (fun f -> with_store t f);
  }
