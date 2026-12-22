(* Deterministic sans-I/O Raft cluster simulator parameterized over Raft_core.S. *)

open Recollect
open Raft_core

module Make (E : Raft_core.S) = struct
  type wal = {
    mutable hs : hard_state;
    mutable cs : conf_state;
    mutable snap : snapshot_meta option;
    mutable first_idx : index;
    mutable entries : entry list;
    mutable applied : index;
    mutable committed_log : entry list;
    mutable read_states : read_state list;
    mutable snapshots_installed : snapshot_meta list;
  }

  let empty_cs voters =
    { voters; learners = []; voters_outgoing = []; learners_next = []; auto_leave = false }

  let make_wal voters =
    {
      hs = { term = 0L; vote = None; commit = 0L };
      cs = empty_cs voters;
      snap = None;
      first_idx = 1L;
      entries = [];
      applied = 0L;
      committed_log = [];
      read_states = [];
      snapshots_installed = [];
    }

  let wal_last_index w =
    match List.rev w.entries with
    | (e : entry) :: _ -> e.index
    | [] -> ( match w.snap with Some s -> s.index | None -> 0L )

  let wal_term w idx =
    match w.snap with
    | Some s when idx = s.index -> Ok s.term
    | Some s when idx < s.index -> Error Compacted
    | _ ->
        if idx = 0L then Ok 0L
        else
          match List.find_opt (fun (e : entry) -> e.index = idx) w.entries with
          | Some e -> Ok e.term
          | None -> Error Unavailable

  let log_view_of_wal (w : wal) : log_view =
    {
      initial_state = (fun () -> Ok (w.hs, w.cs));
      entries =
        (fun ~lo ~hi ~max_bytes:_ ->
          if lo < w.first_idx then Error Compacted
          else Ok (List.filter (fun (e : entry) -> e.index >= lo && e.index < hi) w.entries));
      term = (fun idx -> wal_term w idx);
      first_index = (fun () -> Ok w.first_idx);
      last_index = (fun () -> Ok (wal_last_index w));
      snapshot_meta =
        (fun ~request_index ~to_node:_ ->
          match w.snap with
          | Some s when s.index >= request_index -> Ok s
          | _ -> Error Snapshot_temporarily_unavailable);
    }

  let append_wal_entries (w : wal) (ents : entry list) =
    match ents with
    | [] -> ()
    | (first : entry) :: _ ->
        let kept = List.filter (fun (e : entry) -> e.index < first.index) w.entries in
        w.entries <- kept @ ents

  let default_cfg id applied =
    {
      id;
      election_tick = 10;
      heartbeat_tick = 1;
      applied;
      max_size_per_msg = 1024 * 1024;
      max_inflight_msgs = 256;
      pre_vote = true;
      check_quorum = true;
      read_only = Safe;
    }

  type node = { id : node_id; wal : wal; mutable eng : E.t }

  type cluster = {
    nodes : (node_id, node) Hashtbl.t;
    mutable queue : message list;
    blocked : (node_id * node_id, unit) Hashtbl.t;
    mutable drop_pct : int;
    mutable dup_pct : int;
    mutable prng : int;
  }

  let next_rand c =
    c.prng <- ((c.prng * 1103515245) + 12345) land 0x7fffffff;
    c.prng mod 100

  let spawn_node id voters =
    let wal = make_wal voters in
    match E.create (default_cfg id 0L) (log_view_of_wal wal) with
    | Ok eng -> { id; wal; eng }
    | Error _ -> failwith "spawn_node create failed"

  let create ids =
    let nodes = Hashtbl.create 16 in
    List.iter (fun id -> Hashtbl.replace nodes id (spawn_node id ids)) ids;
    { nodes; queue = []; blocked = Hashtbl.create 16; drop_pct = 0; dup_pct = 0; prng = 42 }

  let add_node c id voters = Hashtbl.replace c.nodes id (spawn_node id voters)
  let get_node c id = Hashtbl.find c.nodes id

  let restart_node c id =
    let n = get_node c id in
    match E.create (default_cfg id n.wal.applied) (log_view_of_wal n.wal) with
    | Ok eng -> n.eng <- eng
    | Error _ -> failwith "restart_node failed"

  let partition c group_a group_b =
    List.iter
      (fun a ->
        List.iter
          (fun b ->
            Hashtbl.replace c.blocked (a, b) ();
            Hashtbl.replace c.blocked (b, a) ())
          group_b)
      group_a

  let heal c = Hashtbl.clear c.blocked

  let enqueue c msgs =
    List.iter
      (fun m ->
        if not (Hashtbl.mem c.blocked (m.from_node, m.to_node)) then
          if c.drop_pct > 0 && next_rand c < c.drop_pct then ()
          else (
            c.queue <- c.queue @ [ m ];
            if c.dup_pct > 0 && next_rand c < c.dup_pct then
              c.queue <- m :: c.queue))
      msgs

  let drain_node c (n : node) =
    let rec loop () =
      if E.has_ready n.eng then (
        let rd = E.ready n.eng in
        enqueue c rd.messages;
        (match rd.snapshot with
        | Some s ->
            n.wal.snap <- Some s;
            n.wal.cs <- s.conf_state;
            n.wal.first_idx <- Int64.succ s.index;
            n.wal.entries <- List.filter (fun (e : entry) -> e.index > s.index) n.wal.entries;
            if s.index > n.wal.applied then n.wal.applied <- s.index;
            n.wal.snapshots_installed <- n.wal.snapshots_installed @ [ s ]
        | None -> ());
        append_wal_entries n.wal rd.entries;
        (match rd.hard_state with Some hs -> n.wal.hs <- hs | None -> ());
        enqueue c rd.persisted_messages;
        List.iter
          (fun (e : entry) ->
            if e.index > n.wal.applied then (
              n.wal.applied <- e.index;
              match e.kind with
              | Normal _ -> n.wal.committed_log <- n.wal.committed_log @ [ e ]
              | Conf_change cc -> (
                  match E.apply_conf_change n.eng cc with
                  | Ok cs -> n.wal.cs <- cs
                  | Error _ -> failwith "apply_conf_change failed")))
          rd.committed_entries;
        n.wal.read_states <- n.wal.read_states @ rd.read_states;
        let last_idx = wal_last_index n.wal in
        let last_term = match wal_term n.wal last_idx with Ok t -> t | Error _ -> 0L in
        E.advance n.eng
          { persisted_index = last_idx; persisted_term = last_term; applied_index = n.wal.applied };
        loop ())
    in
    loop ()

  let drain_all c = Hashtbl.iter (fun _ n -> drain_node c n) c.nodes

  let deliver_one c =
    match c.queue with
    | [] -> false
    | m :: rest ->
        c.queue <- rest;
        (match Hashtbl.find_opt c.nodes m.to_node with
        | Some n ->
            ignore (E.step n.eng m);
            drain_node c n;
            (match m.kind with
            | Install_snapshot _ -> (
                match Hashtbl.find_opt c.nodes m.from_node with
                | Some leader ->
                    E.report_snapshot leader.eng ~to_node:m.to_node ~ok:true;
                    drain_node c leader
                | None -> ())
            | _ -> ())
        | None -> ());
        true

  let pump c ~max_steps =
    drain_all c;
    let rec loop k =
      if k <= 0 then ()
      else if deliver_one c then loop (k - 1)
      else ()
    in
    loop max_steps

  let tick_nodes c ids =
    List.iter
      (fun id ->
        let n = get_node c id in
        E.tick n.eng;
        drain_node c n)
      ids;
    pump c ~max_steps:500

  let tick_all c =
    let ids = Hashtbl.fold (fun id _ acc -> id :: acc) c.nodes [] in
    tick_nodes c (List.sort Int64.compare ids)

  let leaders_in c ids =
    List.filter
      (fun id -> (E.status (get_node c id).eng).role = Leader)
      ids

  let elect_leader c ids =
    let rec loop n =
      if n <= 0 then failwith "no leader elected"
      else
        match leaders_in c ids with
        | [ lid ] -> lid
        | [] ->
            tick_nodes c ids;
            loop (n - 1)
        | _ -> failwith "multiple leaders in same partition"
    in
    loop 80

  let compact_node c id ~meta =
    let n = get_node c id in
    n.wal.snap <- Some meta;
    n.wal.first_idx <- Int64.succ meta.index;
    n.wal.entries <- List.filter (fun (e : entry) -> e.index > meta.index) n.wal.entries;
    let last_idx = wal_last_index n.wal in
    let last_term = match wal_term n.wal last_idx with Ok t -> t | Error _ -> 0L in
    E.advance n.eng
      { persisted_index = last_idx; persisted_term = last_term; applied_index = n.wal.applied }

  let normal_payloads (n : node) =
    List.filter_map
      (fun (e : entry) -> match e.kind with Normal s when s <> "" -> Some s | _ -> None)
      n.wal.committed_log
end
