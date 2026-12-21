(* UFS-DURABLE-1 Replication Verification Suite (pure OCaml 5 stdlib + unix):
   - Suite A: Seeded Deterministic Network-Fault Simulator (packet drop,
     reordering, duplication, asymmetric partitions, 3-vs-2 partition subtlety,
     partial-tail reconciliation, persisted fencing across crash+restart).
   - Suite B: Real Multi-Process 3-Peer Loopback TCP Quorum Test driving
     ../bin/recollect_peer.exe over real sockets with SIGKILL, persisted
     fence.rcl across restart, Seal, and FetchCommitted authoritative repair. *)

open Recollect

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let check cond msg =
  if not cond then failwith ("ASSERTION FAILED: " ^ msg)

let make_test_frame ?(stream = "uf.repl_test") ~epoch ~lsn ~request_id ~rev
    ~ts ~entity_type ~key ~payload () : Frame.t =
  Frame.make ~lineage:"sim" ~stream ~epoch ~lsn ~request_id ~prev_key_lsn:None
    ~rev ~commit_ts_ms:ts ~valid_from_ms:ts ~entity_type ~key ~schema:"test.record@1"
    ~author:"test" ~prev_frame_crc:0l
    payload

(* ========================================================================= *)
(* Suite A: Deterministic Network-Fault Simulator                            *)
(* ========================================================================= *)

module Sim = struct
  type rpc_req =
    | Req_append of {
        req_seq : int;
        epoch : int64;
        lac : int64;
        frame : Frame.t;
      }
    | Req_fence of { req_seq : int; epoch : int64 }
    | Req_seal of { req_seq : int; epoch : int64; committed_lsn : int64 }
    | Req_read of { req_seq : int; from_lsn : int64; limit : int }
    | Req_get_key of { req_seq : int; entity_type : string; key : string }
    | Req_fetch_committed of { req_seq : int; up_to_lsn : int64 }

  type rpc_resp =
    | Resp_append of (int * (Net_peer.append_ack, Net_peer.peer_error) result)
    | Resp_fence of
        (int * (Net_peer.fence_ack * int64, Net_peer.peer_error) result)
    | Resp_seal of (int * (Net_peer.seal_ack, Net_peer.peer_error) result)
    | Resp_read of (int * (int64 * Frame.t list, Net_peer.peer_error) result)
    | Resp_get_key of (int * (Frame.t option, Net_peer.peer_error) result)
    | Resp_fetch_committed of
        (int * (Net_peer.fetch_result, Net_peer.peer_error) result)

  type packet =
    | Request of rpc_req
    | Response of rpc_resp

  type persisted_state = {
    mutable disk_frames : Frame.t list;
    mutable fenced_epoch : int64;
    mutable current_epoch : int64;
    mutable persisted_lac : int64;
    mutable sealed_up_to_lsn : int64;
    mutable sealed_digest : string option;
  }

  type node = {
    id : string;
    disk : persisted_state;
    mutable alive : bool;
    volatile_keydir : (string, Frame.t) Hashtbl.t;
    mutable volatile_restarts : int;
    mutable received_packets : int;
  }

  type event = {
    deliver_tick : int;
    seq : int;
    src : string;
    dst : string;
    pkt : packet;
  }

  type net_stats = {
    mutable sent : int;
    mutable delivered : int;
    mutable dropped_link : int;
    mutable dropped_fault : int;
    mutable dropped_down : int;
    mutable duplicated : int;
    mutable reordered : int;
  }

  type t = {
    rng : Random.State.t;
    mutable now : int;
    mutable next_seq : int;
    mutable next_req_seq : int;
    mutable queue : event list;
    nodes : (string, node) Hashtbl.t;
    blocked_links : (string * string, unit) Hashtbl.t;
    inbox : (string, (string * rpc_resp) list) Hashtbl.t;
    mutable drop_rate : float;
    mutable dup_rate : float;
    mutable min_delay : int;
    mutable max_delay : int;
    stats : net_stats;
  }

  let create_node id =
    {
      id;
      disk =
        {
          disk_frames = [];
          fenced_epoch = 0L;
          current_epoch = 1L;
          persisted_lac = 0L;
          sealed_up_to_lsn = 0L;
          sealed_digest = None;
        };
      alive = true;
      volatile_keydir = Hashtbl.create 32;
      volatile_restarts = 0;
      received_packets = 0;
    }

  let create ~seed node_ids : t =
    let nodes = Hashtbl.create 16 in
    List.iter (fun id -> Hashtbl.replace nodes id (create_node id)) node_ids;
    {
      rng = Random.State.make [| seed |];
      now = 0;
      next_seq = 0;
      next_req_seq = 0;
      queue = [];
      nodes;
      blocked_links = Hashtbl.create 32;
      inbox = Hashtbl.create 16;
      drop_rate = 0.0;
      dup_rate = 0.0;
      min_delay = 1;
      max_delay = 1;
      stats =
        {
          sent = 0;
          delivered = 0;
          dropped_link = 0;
          dropped_fault = 0;
          dropped_down = 0;
          duplicated = 0;
          reordered = 0;
        };
    }

  let get_node sim id =
    match Hashtbl.find_opt sim.nodes id with
    | Some n -> n
    | None -> failwith ("unknown sim node: " ^ id)

  let set_faults sim ~drop_rate ~dup_rate ~min_delay ~max_delay =
    sim.drop_rate <- drop_rate;
    sim.dup_rate <- dup_rate;
    sim.min_delay <- min_delay;
    sim.max_delay <- max_delay

  let block_link sim ~src ~dst =
    Hashtbl.replace sim.blocked_links (src, dst) ()

  let heal_all sim = Hashtbl.clear sim.blocked_links

  let partition_groups sim g1 g2 =
    heal_all sim;
    List.iter
      (fun a ->
        List.iter
          (fun b ->
            block_link sim ~src:a ~dst:b;
            block_link sim ~src:b ~dst:a)
          g2)
      g1

  let effective_committed (n : node) : int64 =
    let durable =
      match List.rev n.disk.disk_frames with
      | [] -> 0L
      | last :: _ -> last.Frame.lsn
    in
    Int64.min durable
      (Int64.max n.disk.persisted_lac n.disk.sealed_up_to_lsn)

  let durable_lsn (n : node) : int64 =
    match List.rev n.disk.disk_frames with
    | [] -> 0L
    | last :: _ -> last.Frame.lsn

  let rebuild_volatile_keydir (n : node) =
    Hashtbl.clear n.volatile_keydir;
    let c = effective_committed n in
    List.iter
      (fun (f : Frame.t) ->
        if f.Frame.lsn <= c then
          let ck =
            Frame.composite_key ~stream:f.Frame.stream
              ~entity_type:f.Frame.entity_type ~key:f.Frame.key
          in
          Hashtbl.replace n.volatile_keydir ck f)
      n.disk.disk_frames

  let crash_node sim id =
    let n = get_node sim id in
    n.alive <- false;
    Hashtbl.clear n.volatile_keydir

  let restart_node sim id =
    let n = get_node sim id in
    n.alive <- true;
    n.volatile_restarts <- n.volatile_restarts + 1;
    rebuild_volatile_keydir n

  let insert_event sim ev =
    let rec ins = function
      | [] -> [ ev ]
      | x :: xs as lst ->
          if
            ev.deliver_tick < x.deliver_tick
            || (ev.deliver_tick = x.deliver_tick && ev.seq < x.seq)
          then ev :: lst
          else x :: ins xs
    in
    sim.queue <- ins sim.queue

  let sample_delay sim =
    if sim.max_delay <= sim.min_delay then sim.min_delay
    else sim.min_delay + Random.State.int sim.rng (sim.max_delay - sim.min_delay + 1)

  let send_packet sim ~src ~dst pkt =
    sim.stats.sent <- sim.stats.sent + 1;
    if Hashtbl.mem sim.blocked_links (src, dst) then
      sim.stats.dropped_link <- sim.stats.dropped_link + 1
    else if sim.drop_rate > 0.0 && Random.State.float sim.rng 1.0 < sim.drop_rate
    then sim.stats.dropped_fault <- sim.stats.dropped_fault + 1
    else
      let d1 = sample_delay sim in
      if d1 > sim.min_delay then sim.stats.reordered <- sim.stats.reordered + 1;
      sim.next_seq <- sim.next_seq + 1;
      insert_event sim
        { deliver_tick = sim.now + d1; seq = sim.next_seq; src; dst; pkt };
      if sim.dup_rate > 0.0 && Random.State.float sim.rng 1.0 < sim.dup_rate
      then (
        sim.stats.duplicated <- sim.stats.duplicated + 1;
        let d2 = sample_delay sim + 1 in
        sim.next_seq <- sim.next_seq + 1;
        insert_event sim
          { deliver_tick = sim.now + d2; seq = sim.next_seq; src; dst; pkt })

  let payload_digest (f : Frame.t) =
    Frame.payload_digest ~valid_from_ms:f.Frame.valid_from_ms
      ~valid_to_ms:f.Frame.valid_to_ms ~entity_type:f.Frame.entity_type
      ~key:f.Frame.key ~kind:f.Frame.kind ~schema:f.Frame.schema ~author:f.Frame.author
      ~basis:f.Frame.basis ~refs:f.Frame.refs ~payload:f.Frame.payload

  let handle_request_on_node (n : node) (req : rpc_req) : rpc_resp =
    n.received_packets <- n.received_packets + 1;
    match req with
    | Req_append { req_seq; epoch; lac; frame } ->
        if epoch <= 0L then
          Resp_append (req_seq, Error (Net_peer.Rejected "epoch must be positive"))
        else if n.disk.fenced_epoch > 0L && epoch <= n.disk.fenced_epoch then
          Resp_append
            ( req_seq,
              Error
                (Net_peer.Fenced
                   {
                     fenced_epoch = n.disk.fenced_epoch;
                     got_epoch = epoch;
                     reason =
                       Printf.sprintf "node %s fenced at epoch %Ld" n.id
                         n.disk.fenced_epoch;
                   }) )
        else if epoch < n.disk.current_epoch then
          Resp_append
            ( req_seq,
              Error
                (Net_peer.Fenced
                   {
                     fenced_epoch = n.disk.current_epoch;
                     got_epoch = epoch;
                     reason =
                       Printf.sprintf "node %s already at epoch %Ld" n.id
                         n.disk.current_epoch;
                   }) )
        else
          let existing_by_req =
            if frame.Frame.request_id = "" then None
            else
              List.find_opt
                (fun (f : Frame.t) ->
                  String.equal f.Frame.request_id frame.Frame.request_id)
                n.disk.disk_frames
          in
          let existing_by_lsn =
            List.find_opt
              (fun (f : Frame.t) -> f.Frame.lsn = frame.Frame.lsn)
              n.disk.disk_frames
          in
          let d_lsn = durable_lsn n in
          let expected_next = Int64.succ d_lsn in
          let advance_lac new_d =
            n.disk.current_epoch <- Int64.max n.disk.current_epoch epoch;
            if lac > 0L then
              n.disk.persisted_lac <-
                Int64.max n.disk.persisted_lac (Int64.min lac new_d);
            rebuild_volatile_keydir n
          in
          (match (existing_by_req, existing_by_lsn) with
          | Some ex, _ ->
              if String.equal (payload_digest ex) (payload_digest frame) then (
                advance_lac d_lsn;
                Resp_append
                  ( req_seq,
                    Ok
                      {
                        Net_peer.lsn = ex.Frame.lsn;
                        rev = ex.Frame.rev;
                        epoch;
                        deduplicated = true;
                      } ))
              else
                Resp_append
                  ( req_seq,
                    Error (Net_peer.Rejected "request_id payload conflict") )
          | None, Some ex ->
              if String.equal (payload_digest ex) (payload_digest frame) then (
                advance_lac d_lsn;
                Resp_append
                  ( req_seq,
                    Ok
                      {
                        Net_peer.lsn = ex.Frame.lsn;
                        rev = ex.Frame.rev;
                        epoch;
                        deduplicated = true;
                      } ))
              else
                Resp_append
                  ( req_seq,
                    Error
                      (Net_peer.Rejected
                         (Printf.sprintf
                            "cannot reuse lsn %Ld with conflicting payload"
                            frame.Frame.lsn)) )
          | None, None ->
              if frame.Frame.lsn <> expected_next then
                Resp_append
                  ( req_seq,
                    Error
                      (Net_peer.Rejected
                         (Printf.sprintf "out-of-order lsn: expected %Ld got %Ld"
                            expected_next frame.Frame.lsn)) )
              else (
                n.disk.disk_frames <- n.disk.disk_frames @ [ frame ];
                advance_lac frame.Frame.lsn;
                Resp_append
                  ( req_seq,
                    Ok
                      {
                        Net_peer.lsn = frame.Frame.lsn;
                        rev = frame.Frame.rev;
                        epoch;
                        deduplicated = false;
                      } )))
    | Req_fence { req_seq; epoch } ->
        n.disk.fenced_epoch <- Int64.max n.disk.fenced_epoch epoch;
        n.disk.current_epoch <-
          Int64.max n.disk.current_epoch n.disk.fenced_epoch;
        Resp_fence
          ( req_seq,
            Ok
              ( {
                  Net_peer.fenced_epoch = n.disk.fenced_epoch;
                  highest_lsn = durable_lsn n;
                },
                effective_committed n ) )
    | Req_seal { req_seq; epoch; committed_lsn } ->
        if epoch < n.disk.fenced_epoch then
          Resp_seal
            ( req_seq,
              Error
                (Net_peer.Fenced
                   {
                     fenced_epoch = n.disk.fenced_epoch;
                     got_epoch = epoch;
                     reason = "seal epoch < fenced_epoch";
                   }) )
        else if committed_lsn > durable_lsn n then
          Resp_seal
            ( req_seq,
              Error (Net_peer.Rejected "seal committed_lsn > durable_lsn") )
        else (
          (* Authoritative seal trims any uncommitted tail > committed_lsn,
             ensuring uncommitted partial tails are NEVER promoted. *)
          let prefix =
            List.filter
              (fun (f : Frame.t) -> f.Frame.lsn <= committed_lsn)
              n.disk.disk_frames
          in
          n.disk.disk_frames <- prefix;
          let digest_hex = Net_peer.compute_prefix_digest prefix in
          n.disk.sealed_up_to_lsn <- committed_lsn;
          n.disk.sealed_digest <- Some digest_hex;
          n.disk.persisted_lac <- Int64.max n.disk.persisted_lac committed_lsn;
          n.disk.current_epoch <- Int64.max n.disk.current_epoch epoch;
          rebuild_volatile_keydir n;
          Resp_seal
            ( req_seq,
              Ok
                {
                  Net_peer.epoch;
                  sealed_up_to_lsn = committed_lsn;
                  digest_hex;
                } ))
    | Req_read { req_seq; from_lsn; limit } ->
        let c = effective_committed n in
        let rec take k acc = function
          | [] -> List.rev acc
          | _ when k <= 0 -> List.rev acc
          | x :: xs -> take (k - 1) (x :: acc) xs
        in
        let frames =
          n.disk.disk_frames
          |> List.filter (fun (f : Frame.t) ->
                 f.Frame.lsn >= from_lsn && f.Frame.lsn <= c)
          |> take limit []
        in
        Resp_read (req_seq, Ok (c, frames))
    | Req_get_key { req_seq; entity_type; key } ->
        rebuild_volatile_keydir n;
        let found =
          Hashtbl.fold
            (fun _ (f : Frame.t) acc ->
              if
                String.equal f.Frame.entity_type entity_type
                && String.equal f.Frame.key key
              then
                match acc with
                | None -> Some f
                | Some prev ->
                    if f.Frame.lsn > prev.Frame.lsn then Some f else acc
              else acc)
            n.volatile_keydir None
        in
        Resp_get_key (req_seq, Ok found)
    | Req_fetch_committed { req_seq; up_to_lsn } ->
        let c = effective_committed n in
        if up_to_lsn > c then
          Resp_fetch_committed
            ( req_seq,
              Error
                (Net_peer.Rejected "requested up_to_lsn exceeds committed frontier")
            )
        else
          let prefix =
            List.filter
              (fun (f : Frame.t) -> f.Frame.lsn <= up_to_lsn)
              n.disk.disk_frames
          in
          let digest_hex = Net_peer.compute_prefix_digest prefix in
          Resp_fetch_committed
            ( req_seq,
              Ok { Net_peer.up_to_lsn; digest_hex; frames = prefix } )

  let push_inbox sim dst src resp =
    let existing =
      match Hashtbl.find_opt sim.inbox dst with Some xs -> xs | None -> []
    in
    Hashtbl.replace sim.inbox dst ((src, resp) :: existing)

  let drain_inbox sim client_id =
    let items =
      match Hashtbl.find_opt sim.inbox client_id with
      | Some xs -> List.rev xs
      | None -> []
    in
    Hashtbl.remove sim.inbox client_id;
    items

  let run_until_idle sim ~max_steps =
    let steps = ref 0 in
    while sim.queue <> [] && !steps < max_steps do
      match sim.queue with
      | [] -> ()
      | ev :: rest ->
          sim.queue <- rest;
          sim.now <- ev.deliver_tick;
          incr steps;
          match ev.pkt with
          | Request req -> (
              match Hashtbl.find_opt sim.nodes ev.dst with
              | None -> ()
              | Some n ->
                  if not n.alive then
                    sim.stats.dropped_down <- sim.stats.dropped_down + 1
                  else (
                    sim.stats.delivered <- sim.stats.delivered + 1;
                    let resp = handle_request_on_node n req in
                    send_packet sim ~src:ev.dst ~dst:ev.src (Response resp)))
          | Response resp ->
              sim.stats.delivered <- sim.stats.delivered + 1;
              push_inbox sim ev.dst ev.src resp
    done

  let alloc_req_seq sim =
    sim.next_req_seq <- sim.next_req_seq + 1;
    sim.next_req_seq

  (* Deduplicate responses by peer id (first response for req_seq wins). *)
  let collect_unique_by_peer replies =
    let seen = Hashtbl.create 8 in
    List.filter
      (fun (peer, _) ->
        if Hashtbl.mem seen peer then false
        else (
          Hashtbl.replace seen peer ();
          true))
      replies

  let rpc_quorum_append sim ~client ~ensemble ~qa ~epoch ~lac frame =
    let rseq = alloc_req_seq sim in
    List.iter
      (fun dst ->
        send_packet sim ~src:client ~dst
          (Request (Req_append { req_seq = rseq; epoch; lac; frame })))
      ensemble;
    run_until_idle sim ~max_steps:1000;
    let replies =
      drain_inbox sim client
      |> List.filter_map (function
           | peer, Resp_append (s, res) when s = rseq -> Some (peer, res)
           | _ -> None)
      |> collect_unique_by_peer
    in
    let acks =
      List.filter_map
        (function peer, Ok ack -> Some (peer, ack) | _ -> None)
        replies
    in
    let errs =
      List.filter_map
        (function peer, Error e -> Some (peer, e) | _ -> None)
        replies
    in
    if List.length acks >= qa then Ok (acks, errs)
    else
      let fenced_opt =
        List.find_map
          (fun (_, e) -> match e with Net_peer.Fenced _ -> Some e | _ -> None)
          errs
      in
      match fenced_opt with
      | Some fe -> Error (fe, acks, errs)
      | None ->
          Error
            ( Net_peer.Unresolved
                (Printf.sprintf "quorum shortfall %d/%d" (List.length acks) qa),
              acks,
              errs )

  let rpc_quorum_fence sim ~client ~ensemble ~qf ~epoch =
    let rseq = alloc_req_seq sim in
    List.iter
      (fun dst ->
        send_packet sim ~src:client ~dst
          (Request (Req_fence { req_seq = rseq; epoch })))
      ensemble;
    run_until_idle sim ~max_steps:1000;
    let replies =
      drain_inbox sim client
      |> List.filter_map (function
           | peer, Resp_fence (s, Ok v) when s = rseq -> Some (peer, v)
           | _ -> None)
      |> collect_unique_by_peer
    in
    if List.length replies >= qf then Ok replies
    else Error (List.length replies, replies)

  let rpc_seal sim ~client ~dst ~epoch ~committed_lsn =
    let rseq = alloc_req_seq sim in
    send_packet sim ~src:client ~dst
      (Request (Req_seal { req_seq = rseq; epoch; committed_lsn }));
    run_until_idle sim ~max_steps:500;
    let replies =
      drain_inbox sim client
      |> List.filter_map (function
           | peer, Resp_seal (s, res) when s = rseq && peer = dst -> Some res
           | _ -> None)
    in
    match replies with
    | r :: _ -> r
    | [] -> Error (Net_peer.Transport_error "dropped seal")

  let rpc_get_key sim ~client ~dst ~entity_type ~key =
    let rseq = alloc_req_seq sim in
    send_packet sim ~src:client ~dst
      (Request (Req_get_key { req_seq = rseq; entity_type; key }));
    run_until_idle sim ~max_steps:500;
    let replies =
      drain_inbox sim client
      |> List.filter_map (function
           | peer, Resp_get_key (s, res) when s = rseq && peer = dst -> Some res
           | _ -> None)
    in
    match replies with
    | r :: _ -> r
    | [] -> Error (Net_peer.Transport_error "dropped get_key")

  let rpc_read sim ~client ~dst ~from_lsn ~limit =
    let rseq = alloc_req_seq sim in
    send_packet sim ~src:client ~dst
      (Request (Req_read { req_seq = rseq; from_lsn; limit }));
    run_until_idle sim ~max_steps:500;
    let replies =
      drain_inbox sim client
      |> List.filter_map (function
           | peer, Resp_read (s, res) when s = rseq && peer = dst -> Some res
           | _ -> None)
    in
    match replies with
    | r :: _ -> r
    | [] -> Error (Net_peer.Transport_error "dropped read")

  let rpc_fetch_committed sim ~client ~dst ~up_to_lsn =
    let rseq = alloc_req_seq sim in
    send_packet sim ~src:client ~dst
      (Request (Req_fetch_committed { req_seq = rseq; up_to_lsn }));
    run_until_idle sim ~max_steps:500;
    let replies =
      drain_inbox sim client
      |> List.filter_map (function
           | peer, Resp_fetch_committed (s, res) when s = rseq && peer = dst ->
               Some res
           | _ -> None)
    in
    match replies with
    | r :: _ -> r
    | [] -> Error (Net_peer.Transport_error "dropped fetch_committed")
end

(* --- Suite A1: UFS-DURABLE-1 3-vs-2 Partition Subtlety --- *)
let test_sim_3_vs_2_partition () =
  let nodes = [ "N1"; "N2"; "N3"; "N4"; "N5" ] in
  let ensemble = [ "N1"; "N2"; "N3" ] in
  let sim = Sim.create ~seed:101 nodes in
  (* Commit LSN 1 and LSN 2 under epoch 1 from W1 on N1 *)
  let f1 =
    make_test_frame ~epoch:1L ~lsn:1L ~request_id:"a1-r1" ~rev:1L ~ts:100L
      ~entity_type:"doc" ~key:"k1" ~payload:"v1" ()
  in
  let f2 =
    make_test_frame ~epoch:1L ~lsn:2L ~request_id:"a1-r2" ~rev:2L ~ts:200L
      ~entity_type:"doc" ~key:"k1" ~payload:"v2" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"N1" ~ensemble ~qa:2 ~epoch:1L ~lac:1L f1
   with
  | Ok (acks, _) -> check (List.length acks = 3) "LSN 1 must ack on all 3 peers"
  | Error _ -> failwith "LSN 1 must commit");
  (match
     Sim.rpc_quorum_append sim ~client:"N1" ~ensemble ~qa:2 ~epoch:1L ~lac:2L f2
   with
  | Ok (acks, _) -> check (List.length acks = 3) "LSN 2 must ack on all 3 peers"
  | Error _ -> failwith "LSN 2 must commit");

  (* Partition {N1, N2} (2 of 5 nodes, 2 of 3 data replicas) from
     {N3, N4, N5} (3 of 5 nodes, only 1 of 3 data replicas!). *)
  Sim.partition_groups sim [ "N1"; "N2" ] [ "N3"; "N4"; "N5" ];

  (* 1. {N3, N4, N5} challenger W2 (on N4) tries to fence old ensemble [N1,N2,N3].
        Must FAIL: can only reach N3 (1 of 3 replicas < quorum 2). *)
  (match Sim.rpc_quorum_fence sim ~client:"N4" ~ensemble ~qf:2 ~epoch:1L with
  | Ok _ ->
      failwith
        "3-node majority {N3,N4,N5} MUST NOT fence [N1,N2,N3] with only 1 data replica"
  | Error (got, _) ->
      check (got = 1)
        (Printf.sprintf "expected exactly 1 fence reply (N3), got %d" got));

  (* 2. Even if W2 illegally tries to append in epoch 2 directly to [N1,N2,N3],
        it CANNOT reach Qa=2 on the ensemble. *)
  let f3_illegal =
    make_test_frame ~epoch:2L ~lsn:3L ~request_id:"a1-illegal-r3" ~rev:3L
      ~ts:300L ~entity_type:"doc" ~key:"k1" ~payload:"split-brain-attempt" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"N4" ~ensemble ~qa:2 ~epoch:2L ~lac:2L
       f3_illegal
   with
  | Ok _ ->
      failwith "{N3,N4,N5} MUST NOT commit writes on ensemble [N1,N2,N3]"
  | Error (Net_peer.Unresolved _, acks, _) ->
      check (List.length acks <= 1) "at most N3 could ack on the 3-node side"
  | Error (e, _, _) ->
      failwith
        ("expected Unresolved quorum shortfall on {N3,N4,N5}, got "
        ^ Net_peer.string_of_peer_error e));

  (* 3. Meanwhile, W1 on {N1, N2} holds 2 of 3 data replicas and legitimately
        commits LSN 3 (Qa=2 on N1 and N2)! *)
  let f3_legit =
    make_test_frame ~epoch:1L ~lsn:3L ~request_id:"a1-legit-r3" ~rev:3L ~ts:310L
      ~entity_type:"doc" ~key:"k1" ~payload:"v3-from-N1-N2" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"N1" ~ensemble ~qa:2 ~epoch:1L ~lac:3L
       f3_legit
   with
  | Ok (acks, _) ->
      check (List.length acks = 2)
        "W1 on {N1,N2} must commit LSN 3 with Qa=2 across N1 and N2"
  | Error (e, _, _) ->
      failwith ("W1 on {N1,N2} should commit LSN 3: " ^ Net_peer.string_of_peer_error e));

  (* 4. Heal partition; W2 fences epoch 1 across [N1,N2,N3] (fenced_epoch = 1). *)
  Sim.heal_all sim;
  let fence_replies =
    match Sim.rpc_quorum_fence sim ~client:"N4" ~ensemble ~qf:2 ~epoch:1L with
    | Ok r -> r
    | Error (n, _) ->
        failwith (Printf.sprintf "fence after heal failed with %d replies" n)
  in
  check (List.length fence_replies = 3) "fence after heal reaches all 3 peers";
  let highest_seen =
    List.fold_left
      (fun acc (_, ((ack : Net_peer.fence_ack), _)) ->
        Int64.max acc ack.highest_lsn)
      0L fence_replies
  in
  check (highest_seen = 3L)
    "fence quorum must discover W1's committed LSN 3 from N1/N2";

  (* Seal N1 & N2 at committed_lsn=3 (N3 had an uncommitted illegal tail at LSN 3
     with lac=2; sealing N3 at 2 discards its uncommitted tail before repair!). *)
  let s1 =
    match Sim.rpc_seal sim ~client:"N4" ~dst:"N1" ~epoch:2L ~committed_lsn:3L with
    | Ok s -> s
    | Error e -> failwith ("seal N1: " ^ Net_peer.string_of_peer_error e)
  in
  let s2 =
    match Sim.rpc_seal sim ~client:"N4" ~dst:"N2" ~epoch:2L ~committed_lsn:3L with
    | Ok s -> s
    | Error e -> failwith ("seal N2: " ^ Net_peer.string_of_peer_error e)
  in
  check (String.equal s1.digest_hex s2.digest_hex)
    "N1 and N2 sealed digests at LSN 3 must match";
  (* Trim N3's uncommitted divergent LSN 3 by sealing N3 at its committed prefix 2,
     then authoritatively repair N3 from N1's FetchCommitted(3)! *)
  (match Sim.rpc_seal sim ~client:"N4" ~dst:"N3" ~epoch:2L ~committed_lsn:2L with
  | Ok _ -> ()
  | Error e -> failwith ("seal N3 at 2: " ^ Net_peer.string_of_peer_error e));
  let fetched =
    match Sim.rpc_fetch_committed sim ~client:"N4" ~dst:"N1" ~up_to_lsn:3L with
    | Ok r -> r
    | Error e -> failwith ("fetch N1: " ^ Net_peer.string_of_peer_error e)
  in
  check (String.equal fetched.digest_hex s1.digest_hex)
    "FetchCommitted digest must match N1's Seal digest";
  List.iter
    (fun (f : Frame.t) ->
      if f.Frame.lsn > 2L then
        match
          Sim.rpc_quorum_append sim ~client:"N4" ~ensemble:[ "N3" ] ~qa:1
            ~epoch:2L ~lac:3L f
        with
        | Ok _ -> ()
        | Error (e, _, _) ->
            failwith ("repair N3: " ^ Net_peer.string_of_peer_error e))
    fetched.frames;
  let s3 =
    match Sim.rpc_seal sim ~client:"N4" ~dst:"N3" ~epoch:2L ~committed_lsn:3L with
    | Ok s -> s
    | Error e -> failwith ("seal N3 at 3: " ^ Net_peer.string_of_peer_error e)
  in
  check (String.equal s3.digest_hex s1.digest_hex)
    "repaired N3 BLAKE2B-256 digest must match N1 and N2";
  check ((Sim.get_node sim "N3").disk.sealed_digest = Some s1.digest_hex)
    "N3 persisted sealed_digest must match N1";

  (* 5. Inject stale, duplicate, and reordered packets from old epoch-1 writer W1!
        All must be REJECTED with Fenced. *)
  Sim.set_faults sim ~drop_rate:0.0 ~dup_rate:1.0 ~min_delay:1 ~max_delay:4;
  let f4_stale =
    make_test_frame ~epoch:1L ~lsn:4L ~request_id:"a1-stale-w1" ~rev:4L ~ts:400L
      ~entity_type:"doc" ~key:"k1" ~payload:"stale-epoch-1" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"N1" ~ensemble ~qa:2 ~epoch:1L ~lac:3L
       f4_stale
   with
  | Ok _ -> failwith "stale epoch-1 writer MUST be rejected after fence"
  | Error (Net_peer.Fenced { fenced_epoch; got_epoch; _ }, acks, errs) ->
      check (fenced_epoch >= 1L && got_epoch = 1L)
        "fenced error must cite epoch 1";
      check (acks = []) "zero peers may ack stale epoch-1 append";
      check (List.length errs = 3) "all 3 fenced peers must reject stale epoch 1"
  | Error (e, _, _) ->
      failwith ("expected Fenced, got " ^ Net_peer.string_of_peer_error e));
  check (sim.stats.duplicated > 0)
    "fault simulator must have injected duplicated stale packets";

  (* 6. Epoch 2 writer W2 commits LSN 4 cleanly across [N1, N2, N3]. *)
  Sim.set_faults sim ~drop_rate:0.0 ~dup_rate:0.0 ~min_delay:1 ~max_delay:2;
  let f4_ep2 =
    make_test_frame ~epoch:2L ~lsn:4L ~request_id:"a1-ep2-r4" ~rev:4L ~ts:450L
      ~entity_type:"doc" ~key:"k1" ~payload:"v4-epoch-2" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"N4" ~ensemble ~qa:2 ~epoch:2L ~lac:4L
       f4_ep2
   with
  | Ok (acks, _) ->
      check (List.length acks = 3) "epoch-2 LSN 4 must commit on all 3 peers"
  | Error (e, _, _) ->
      failwith ("epoch-2 LSN 4 failed: " ^ Net_peer.string_of_peer_error e));
  Printf.printf
    "  [PASS] Suite A1: 3-vs-2 partition subtlety (2-node side holds 2/3 replicas), fence intersection & stale dup rejection\n%!"

(* --- Suite A2: Partial-Tail Reconciliation & Non-Reuse Safety --- *)
let test_sim_partial_tail () =
  let ensemble = [ "N1"; "N2"; "N3" ] in
  let sim = Sim.create ~seed:202 ("C1" :: "C2" :: ensemble) in
  let f1 =
    make_test_frame ~epoch:1L ~lsn:1L ~request_id:"pt-1" ~rev:1L ~ts:10L
      ~entity_type:"acct" ~key:"A" ~payload:"100" ()
  in
  let f2 =
    make_test_frame ~epoch:1L ~lsn:2L ~request_id:"pt-2" ~rev:2L ~ts:20L
      ~entity_type:"acct" ~key:"A" ~payload:"200" ()
  in
  ignore
    (Sim.rpc_quorum_append sim ~client:"C1" ~ensemble ~qa:2 ~epoch:1L ~lac:1L f1);
  ignore
    (Sim.rpc_quorum_append sim ~client:"C1" ~ensemble ~qa:2 ~epoch:1L ~lac:2L f2);

  (* Block C1 -> N2 and C1 -> N3 so LSN 3 reaches ONLY N1 (1 of 3 peers!). *)
  Sim.block_link sim ~src:"C1" ~dst:"N2";
  Sim.block_link sim ~src:"C1" ~dst:"N3";
  let f3_uncommitted =
    make_test_frame ~epoch:1L ~lsn:3L ~request_id:"pt-3-partial" ~rev:3L ~ts:30L
      ~entity_type:"acct" ~key:"A" ~payload:"UNCOMMITTED-999" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"C1" ~ensemble ~qa:2 ~epoch:1L ~lac:2L
       f3_uncommitted
   with
  | Ok _ -> failwith "1-of-3 partial tail MUST NOT commit"
  | Error (Net_peer.Unresolved _, acks, _) ->
      check (List.length acks = 1) "only N1 should have durably stored LSN 3"
  | Error (e, _, _) ->
      failwith ("expected Unresolved, got " ^ Net_peer.string_of_peer_error e));

  (* Verify NO peer exposes LSN 3 on Read or GetKey (preceding committed value "200" retained!). *)
  Sim.heal_all sim;
  List.iter
    (fun dst ->
      (match Sim.rpc_get_key sim ~client:"C2" ~dst ~entity_type:"acct" ~key:"A" with
      | Ok (Some f) ->
          check (f.Frame.lsn = 2L && String.equal f.Frame.payload "200")
            (Printf.sprintf "node %s exposed uncommitted tail: lsn=%Ld payload=%s"
               dst f.Frame.lsn f.Frame.payload)
      | _ -> failwith ("expected committed key A=200 on " ^ dst));
      match Sim.rpc_read sim ~client:"C2" ~dst ~from_lsn:1L ~limit:10 with
      | Ok (clsn, frames) ->
          check (clsn = 2L && List.length frames = 2)
            (Printf.sprintf "node %s Read must cap at committed_lsn=2" dst)
      | Error e -> failwith ("Read error: " ^ Net_peer.string_of_peer_error e))
    ensemble;

  (* Verify LSN 3 on N1 CANNOT be overwritten / reused with conflicting data! *)
  let f3_conflict =
    make_test_frame ~epoch:1L ~lsn:3L ~request_id:"pt-3-conflict" ~rev:3L ~ts:35L
      ~entity_type:"acct" ~key:"A" ~payload:"CONFLICTING-777" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"C1" ~ensemble:[ "N1" ] ~qa:1 ~epoch:1L
       ~lac:2L f3_conflict
   with
  | Ok _ ->
      failwith "N1 MUST NOT reuse occupied LSN 3 with conflicting payload"
  | Error (_, _, errs) ->
      check
        (List.exists
           (fun (_, e) -> match e with Net_peer.Rejected _ -> true | _ -> false)
           errs)
        "conflicting LSN 3 reuse must return Rejected");

  (* New writer C2 fences epoch 1 across [N1, N2, N3] and seals authoritative
     committed extent LSN 2, discarding N1's uncommitted tail without ever
     promoting or exposing it! *)
  let freplies =
    match Sim.rpc_quorum_fence sim ~client:"C2" ~ensemble ~qf:2 ~epoch:1L with
    | Ok r -> r
    | Error _ -> failwith "C2 fence must succeed"
  in
  let min_lac =
    List.fold_left
      (fun acc (_, (_, lac)) -> Int64.min acc lac)
      Int64.max_int freplies
  in
  check (min_lac = 2L) "committed lac across ensemble must be 2";
  let digests =
    List.map
      (fun dst ->
        match
          Sim.rpc_seal sim ~client:"C2" ~dst ~epoch:2L ~committed_lsn:2L
        with
        | Ok s -> s.digest_hex
        | Error e -> failwith ("seal failed: " ^ Net_peer.string_of_peer_error e))
      ensemble
  in
  (match digests with
  | [ d1; d2; d3 ] ->
      check (String.equal d1 d2 && String.equal d2 d3)
        "all 3 peers must seal to identical BLAKE2B-256 digest after partial-tail trim"
  | _ -> assert false);
  check (Sim.durable_lsn (Sim.get_node sim "N1") = 2L)
    "N1 uncommitted partial tail must be trimmed on authoritative seal";

  (* Now verify 2-of-3 committed tail repair: C2 writes LSN 3 in epoch 2 reaching
     N1 & N2 (dropped to N3), then repairs N3 via FetchCommitted(3). *)
  Sim.block_link sim ~src:"C2" ~dst:"N3";
  let f3_ep2 =
    make_test_frame ~epoch:2L ~lsn:3L ~request_id:"pt-3-ep2" ~rev:3L ~ts:40L
      ~entity_type:"acct" ~key:"A" ~payload:"300-committed-ep2" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"C2" ~ensemble ~qa:2 ~epoch:2L ~lac:3L
       f3_ep2
   with
  | Ok (acks, _) -> check (List.length acks = 2) "LSN 3 ep2 commits on N1 & N2"
  | Error (e, _, _) ->
      failwith ("LSN 3 ep2 failed: " ^ Net_peer.string_of_peer_error e));
  Sim.heal_all sim;
  let fetched =
    match Sim.rpc_fetch_committed sim ~client:"C2" ~dst:"N2" ~up_to_lsn:3L with
    | Ok r -> r
    | Error e -> failwith ("fetch N2: " ^ Net_peer.string_of_peer_error e)
  in
  List.iter
    (fun (f : Frame.t) ->
      if f.Frame.lsn > 2L then
        ignore
          (Sim.rpc_quorum_append sim ~client:"C2" ~ensemble:[ "N3" ] ~qa:1
             ~epoch:2L ~lac:3L f))
    fetched.frames;
  let s3 =
    match Sim.rpc_seal sim ~client:"C2" ~dst:"N3" ~epoch:2L ~committed_lsn:3L with
    | Ok s -> s
    | Error e -> failwith ("seal N3: " ^ Net_peer.string_of_peer_error e)
  in
  check (String.equal s3.digest_hex fetched.digest_hex)
    "repaired N3 must match authoritative FetchCommitted BLAKE2B-256 digest";
  Printf.printf
    "  [PASS] Suite A2: partial-tail reconciliation (no exposure, no conflicting LSN reuse, authoritative seal & repair)\n%!"

(* --- Suite A3: Persisted Fencing Across Crash+Restart + Seeded Chaos --- *)
let test_sim_persisted_fence_and_chaos () =
  let ensemble = [ "N1"; "N2"; "N3" ] in
  let sim = Sim.create ~seed:303 ("W_OLD" :: "W_NEW" :: ensemble) in

  (* Commit LSN 1 in epoch 1, then fence epoch 2 on all 3 peers. *)
  let f1 =
    make_test_frame ~epoch:1L ~lsn:1L ~request_id:"c-1" ~rev:1L ~ts:100L
      ~entity_type:"evt" ~key:"e1" ~payload:"init" ()
  in
  (match
     Sim.rpc_quorum_append sim ~client:"W_OLD" ~ensemble ~qa:2 ~epoch:1L ~lac:1L
       f1
   with
  | Ok _ -> ()
  | Error (e, _, _) -> failwith ("init append: " ^ Net_peer.string_of_peer_error e));
  (match Sim.rpc_quorum_fence sim ~client:"W_NEW" ~ensemble ~qf:2 ~epoch:2L with
  | Ok r -> check (List.length r = 3) "fence epoch 2 on all 3 peers"
  | Error _ -> failwith "fence epoch 2 failed");

  (* Crash N1 and N2 (wiping volatile RAM state) and restart from persisted disk+fence! *)
  Sim.crash_node sim "N1";
  Sim.crash_node sim "N2";
  Sim.restart_node sim "N1";
  Sim.restart_node sim "N2";
  check ((Sim.get_node sim "N1").disk.fenced_epoch = 2L)
    "N1 persisted fenced_epoch=2 must survive crash+restart";
  check ((Sim.get_node sim "N2").disk.fenced_epoch = 2L)
    "N2 persisted fenced_epoch=2 must survive crash+restart";

  (* Turn on seeded packet drop + duplication + reordering chaos AND asymmetric link! *)
  Sim.set_faults sim ~drop_rate:0.15 ~dup_rate:0.25 ~min_delay:1 ~max_delay:6;
  Sim.block_link sim ~src:"W_OLD" ~dst:"N3";

  (* Deliver stale epoch 1 AND epoch 2 appends from W_OLD after restart -> MUST be Fenced! *)
  List.iter
    (fun stale_ep ->
      let f_stale =
        make_test_frame ~epoch:stale_ep ~lsn:2L
          ~request_id:(Printf.sprintf "stale-ep-%Ld" stale_ep)
          ~rev:2L ~ts:200L ~entity_type:"evt" ~key:"e2" ~payload:"stale" ()
      in
      let rec try_until_observed attempts =
        if attempts <= 0 then failwith "expected fenced rejection from restarted peer"
        else
          match
            Sim.rpc_quorum_append sim ~client:"W_OLD" ~ensemble:[ "N1"; "N2" ]
              ~qa:1 ~epoch:stale_ep ~lac:1L f_stale
          with
          | Ok _ ->
              failwith
                (Printf.sprintf
                   "restarted peer MUST NOT accept stale epoch %Ld after fence=2"
                   stale_ep)
          | Error (Net_peer.Fenced { fenced_epoch; _ }, acks, _) ->
              check (fenced_epoch = 2L && acks = [])
                "restarted peers must reject with fenced_epoch=2"
          | Error (Net_peer.Unresolved _, _, _) ->
              (* Packet was dropped by chaos fault injector; retry *)
              try_until_observed (attempts - 1)
          | Error (e, _, _) ->
              failwith ("unexpected error: " ^ Net_peer.string_of_peer_error e)
      in
      try_until_observed 20)
    [ 1L; 2L ];

  (* Heal asymmetric link and commit 15 records in epoch 3 under drop+dup+reorder chaos! *)
  Sim.heal_all sim;
  for i = 2 to 16 do
    let lsn = Int64.of_int i in
    let f =
      make_test_frame ~epoch:3L ~lsn
        ~request_id:(Printf.sprintf "chaos-req-%d" i)
        ~rev:lsn ~ts:(Int64.of_int (i * 100)) ~entity_type:"evt"
        ~key:(Printf.sprintf "k-%d" (i mod 5))
        ~payload:(Printf.sprintf "payload-%d" i) ()
    in
    let rec commit_with_retry attempts =
      if attempts <= 0 then
        failwith (Printf.sprintf "failed to commit chaos LSN %Ld" lsn)
      else
        match
          Sim.rpc_quorum_append sim ~client:"W_NEW" ~ensemble ~qa:2 ~epoch:3L
            ~lac:lsn f
        with
        | Ok _ -> ()
        | Error (Net_peer.Fenced _ as fe, _, _) ->
            failwith ("unexpected fence in epoch 3: " ^ Net_peer.string_of_peer_error fe)
        | Error _ -> commit_with_retry (attempts - 1)
    in
    commit_with_retry 25
  done;

  (* Disable drops and catch up any peer that missed packets during chaos, then Seal all 3! *)
  Sim.set_faults sim ~drop_rate:0.0 ~dup_rate:0.0 ~min_delay:1 ~max_delay:1;
  let best_peer =
    List.fold_left
      (fun best id ->
        if
          Sim.effective_committed (Sim.get_node sim id)
          > Sim.effective_committed (Sim.get_node sim best)
        then id
        else best)
      "N1" ensemble
  in
  let target_lsn = 16L in
  let fetched =
    match
      Sim.rpc_fetch_committed sim ~client:"W_NEW" ~dst:best_peer
        ~up_to_lsn:target_lsn
    with
    | Ok r -> r
    | Error e -> failwith ("fetch best_peer: " ^ Net_peer.string_of_peer_error e)
  in
  check (List.length fetched.frames = 16)
    "authoritative prefix must contain all 16 contiguous frames";
  List.iter
    (fun dst ->
      let cur = Sim.durable_lsn (Sim.get_node sim dst) in
      List.iter
        (fun (f : Frame.t) ->
          if f.Frame.lsn > cur then
            match
              Sim.rpc_quorum_append sim ~client:"W_NEW" ~ensemble:[ dst ] ~qa:1
                ~epoch:3L ~lac:target_lsn f
            with
            | Ok _ -> ()
            | Error (e, _, _) ->
                failwith ("repair " ^ dst ^ ": " ^ Net_peer.string_of_peer_error e))
        fetched.frames;
      match
        Sim.rpc_seal sim ~client:"W_NEW" ~dst ~epoch:3L ~committed_lsn:target_lsn
      with
      | Ok s ->
          check (String.equal s.digest_hex fetched.digest_hex)
            (Printf.sprintf "node %s sealed digest mismatch after chaos repair"
               dst)
      | Error e -> failwith ("seal " ^ dst ^ ": " ^ Net_peer.string_of_peer_error e))
    ensemble;
  check (sim.stats.dropped_fault > 0 && sim.stats.duplicated > 0 && sim.stats.reordered > 0)
    "seeded chaos test must exercise drops, duplications, and reordering";
  Printf.printf
    "  [PASS] Suite A3: persisted fence across crash+restart + chaos (drops=%d, dups=%d, reorders=%d, delivered=%d)\n%!"
    sim.stats.dropped_fault sim.stats.duplicated sim.stats.reordered
    sim.stats.delivered

(* ========================================================================= *)
(* Suite B: Real Multi-Process 3-Peer Loopback TCP Quorum Test               *)
(* ========================================================================= *)

let rec rm_rf path =
  try
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
        let dh = Unix.opendir path in
        Fun.protect
          ~finally:(fun () -> try Unix.closedir dh with Unix.Unix_error _ -> ())
          (fun () ->
            let rec loop () =
              match Unix.readdir dh with
              | "." | ".." -> loop ()
              | entry ->
                  rm_rf (Filename.concat path entry);
                  loop ()
              | exception End_of_file -> ()
            in
            loop ());
        Unix.rmdir path
    | _ -> Unix.unlink path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let pid = Unix.getpid () in
  let rec attempt i =
    let dir =
      Filename.concat base
        (Printf.sprintf "%s_%d_%d_%d" prefix pid
           (int_of_float (Unix.gettimeofday () *. 1000.0) land 0xFFFFF)
           i)
    in
    try
      Unix.mkdir dir 0o755;
      dir
    with Unix.Unix_error (Unix.EEXIST, _, _) -> attempt (i + 1)
  in
  attempt 0

let pick_free_port () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | Unix.ADDR_UNIX _ -> 17500 + (Unix.getpid () mod 1000))

let rec waitpid_eintr pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let kill_and_reap pid_ref =
  match !pid_ref with
  | None -> ()
  | Some pid ->
      pid_ref := None;
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
      let deadline = Unix.gettimeofday () +. 1.5 in
      let rec poll () =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ ->
            if Unix.gettimeofday () < deadline then (
              Unix.sleepf 0.02;
              poll ())
            else (
              (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
              ignore (waitpid_eintr pid))
        | _, _ -> ()
        | exception Unix.Unix_error (Unix.ECHILD, _, _) -> ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> poll ()
      in
      poll ()

let resolve_peer_binary () =
  let candidates = [ "../bin/recollect_peer.exe"; "bin/recollect_peer.exe" ] in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "cannot locate ../bin/recollect_peer.exe"

let spawn_peer ~bin ~id ~dir ~port ~stream ~log_path =
  let log_fd =
    Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644
  in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close log_fd with Unix.Unix_error _ -> ());
      try Unix.close devnull with Unix.Unix_error _ -> ())
    (fun () ->
      let argv =
        [|
          bin;
          "--id";
          id;
          "--dir";
          dir;
          "--port";
          string_of_int port;
          "--stream";
          stream;
        |]
      in
      Unix.create_process bin argv devnull log_fd log_fd)

let wait_for_ping ~port ~timeout_s : Net_peer.pong =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop last_err =
    if Unix.gettimeofday () > deadline then
      failwith
        (Printf.sprintf "peer on port %d did not answer Ping: %s" port last_err)
    else
      match Net_peer.Client.ping ~timeout_s:0.5 ~host:"127.0.0.1" ~port () with
      | Ok pong -> pong
      | Error err ->
          Unix.sleepf 0.03;
          loop (Net_peer.string_of_peer_error err)
  in
  loop "not yet started"

let test_real_tcp_3peer_quorum () =
  let bin = resolve_peer_binary () in
  let root = make_temp_dir "ufs_tcp_3peer" in
  let dir1 = Filename.concat root "p1" in
  let dir2 = Filename.concat root "p2" in
  let dir3 = Filename.concat root "p3" in
  Unix.mkdir dir1 0o755;
  Unix.mkdir dir2 0o755;
  Unix.mkdir dir3 0o755;
  let log1 = Filename.concat root "p1.log" in
  let log2 = Filename.concat root "p2.log" in
  let log3 = Filename.concat root "p3.log" in
  let stream = "uf.tcp_quorum" in
  let pid1 = ref None in
  let pid2 = ref None in
  let pid3 = ref None in
  let port1 = ref (pick_free_port ()) in
  let port2 = ref (pick_free_port ()) in
  let port3 = ref (pick_free_port ()) in
  let make_peers () =
    [
      { Net_peer.peer_id = "peer-1"; host = "127.0.0.1"; port = !port1 };
      { Net_peer.peer_id = "peer-2"; host = "127.0.0.1"; port = !port2 };
      { Net_peer.peer_id = "peer-3"; host = "127.0.0.1"; port = !port3 };
    ]
  in
  Fun.protect
    ~finally:(fun () ->
      kill_and_reap pid1;
      kill_and_reap pid2;
      kill_and_reap pid3;
      rm_rf root)
    (fun () ->
      (* 1. Spawn 3 real recollect_peer.exe processes on ephemeral loopback ports *)
      pid1 :=
        Some
          (spawn_peer ~bin ~id:"peer-1" ~dir:dir1 ~port:!port1 ~stream
             ~log_path:log1);
      pid2 :=
        Some
          (spawn_peer ~bin ~id:"peer-2" ~dir:dir2 ~port:!port2 ~stream
             ~log_path:log2);
      pid3 :=
        Some
          (spawn_peer ~bin ~id:"peer-3" ~dir:dir3 ~port:!port3 ~stream
             ~log_path:log3);
      let pg1 = wait_for_ping ~port:!port1 ~timeout_s:5.0 in
      let pg2 = wait_for_ping ~port:!port2 ~timeout_s:5.0 in
      let pg3 = wait_for_ping ~port:!port3 ~timeout_s:5.0 in
      check
        (pg1.peer_id = "peer-1" && pg2.peer_id = "peer-2"
        && pg3.peer_id = "peer-3")
        "all 3 peers must respond with matching peer_id";
      check
        (pg1.fenced_epoch = 0L && pg2.fenced_epoch = 0L && pg3.fenced_epoch = 0L)
        "fresh peers start unfenced (fenced_epoch=0)";
      Printf.printf
        "  [1] Spawned 3 real TCP peers (ports %d, %d, %d), Ping OK\n%!" !port1
        !port2 !port3;

      (* 2. Run E=3, Qw=3, Qa=2 quorum appends for LSN 1, 2, 3 in epoch 1 *)
      for i = 1 to 3 do
        let lsn = Int64.of_int i in
        let f =
          make_test_frame ~stream ~epoch:1L ~lsn
            ~request_id:(Printf.sprintf "tcp-req-%d" i)
            ~rev:1L ~ts:(Int64.of_int (1000 + i)) ~entity_type:"order"
            ~key:(Printf.sprintf "ord-%d" i)
            ~payload:(Printf.sprintf "{\"seq\":%d}" i) ()
        in
        match
          Net_peer.Client.quorum_append ~peers:(make_peers ()) ~qa:2 ~epoch:1L
            ~lac:lsn f
        with
        | Ok q ->
            check (q.lsn = lsn && List.length q.acks = 3)
              (Printf.sprintf "LSN %Ld expected 3/3 acks, got %d" lsn
                 (List.length q.acks))
        | Error (err, _) ->
            failwith
              (Printf.sprintf "quorum_append LSN %Ld failed: %s" lsn
                 (Net_peer.string_of_peer_error err))
      done;
      (match
         Net_peer.Client.get_key ~host:"127.0.0.1" ~port:!port2
           ~entity_type:"order" ~key:"ord-2" ()
       with
      | Ok (Some f) ->
          check (f.Frame.lsn = 2L && f.Frame.payload = "{\"seq\":2}")
            "Peer 2 O(1) GetKey must return committed ord-2"
      | _ -> failwith "Peer 2 GetKey failed for ord-2");
      Printf.printf
        "  [2] Committed LSN 1..3 across 3 TCP peers (E=3, Qw=3, Qa=2)\n%!";

      (* 3. Kill Peer 2 with real SIGKILL *)
      (match !pid2 with
      | None -> assert false
      | Some p ->
          Unix.kill p Sys.sigkill;
          ignore (waitpid_eintr p);
          pid2 := None);
      Printf.printf "  [3] Killed Peer 2 with SIGKILL\n%!";

      (* 4. Verify writes KEEP COMMITTING on Peers 1 & 3 (Qa=2 satisfied!) *)
      for i = 4 to 5 do
        let lsn = Int64.of_int i in
        let f =
          make_test_frame ~stream ~epoch:1L ~lsn
            ~request_id:(Printf.sprintf "tcp-req-%d" i)
            ~rev:1L ~ts:(Int64.of_int (1000 + i)) ~entity_type:"order"
            ~key:(Printf.sprintf "ord-%d" i)
            ~payload:(Printf.sprintf "{\"seq\":%d,\"after_p2_kill\":true}" i) ()
        in
        match
          Net_peer.Client.quorum_append ~peers:(make_peers ()) ~qa:2 ~epoch:1L
            ~lac:lsn f
        with
        | Ok q ->
            check (q.lsn = lsn && List.length q.acks = 2)
              (Printf.sprintf "LSN %Ld expected 2/3 acks on Peers 1 & 3, got %d"
                 lsn (List.length q.acks));
            check (List.length q.failures = 1)
              "dead Peer 2 must be recorded in failures"
        | Error (err, _) ->
            failwith
              (Printf.sprintf "quorum_append LSN %Ld after SIGKILL failed: %s"
                 lsn (Net_peer.string_of_peer_error err))
      done;
      Printf.printf
        "  [4] Committed LSN 4..5 on surviving Peers 1 & 3 (Qa=2) while Peer 2 is dead\n%!";

      (* 5. Run real TCP Fence(epoch=2) on Peers 1 & 3 (persisting fence.rcl on disk) *)
      let f_ack1 =
        match
          Net_peer.Client.fence ~host:"127.0.0.1" ~port:!port1 ~epoch:2L ()
        with
        | Ok a -> a
        | Error e -> failwith ("fence Peer 1: " ^ Net_peer.string_of_peer_error e)
      in
      let f_ack3 =
        match
          Net_peer.Client.fence ~host:"127.0.0.1" ~port:!port3 ~epoch:2L ()
        with
        | Ok a -> a
        | Error e -> failwith ("fence Peer 3: " ^ Net_peer.string_of_peer_error e)
      in
      check (f_ack1.fenced_epoch = 2L && f_ack1.highest_lsn = 5L)
        "Peer 1 Fence(2) must return fenced_epoch=2, highest_lsn=5";
      check (f_ack3.fenced_epoch = 2L && f_ack3.highest_lsn = 5L)
        "Peer 3 Fence(2) must return fenced_epoch=2, highest_lsn=5";
      check (Sys.file_exists (Filename.concat dir1 "fence.rcl"))
        "Peer 1 fence.rcl must exist on disk";
      check (Sys.file_exists (Filename.concat dir3 "fence.rcl"))
        "Peer 3 fence.rcl must exist on disk";
      Printf.printf
        "  [5] Fenced Peers 1 & 3 at epoch=2 (persisted fence.rcl on disk, highest_lsn=5)\n%!";

      (* 6. Kill Peer 1 with SIGKILL and restart Peer 1 on the exact same disk dir! *)
      (match !pid1 with
      | None -> assert false
      | Some p ->
          Unix.kill p Sys.sigkill;
          ignore (waitpid_eintr p);
          pid1 := None);
      port1 := pick_free_port ();
      pid1 :=
        Some
          (spawn_peer ~bin ~id:"peer-1" ~dir:dir1 ~port:!port1 ~stream
             ~log_path:log1);
      let pg1_restarted = wait_for_ping ~port:!port1 ~timeout_s:5.0 in
      check
        (pg1_restarted.fenced_epoch = 2L && pg1_restarted.durable_lsn = 5L)
        (Printf.sprintf
           "restarted Peer 1 must preserve fenced_epoch=2 (got %Ld) & durable_lsn=5 (got %Ld)"
           pg1_restarted.fenced_epoch pg1_restarted.durable_lsn);

      (* 7. Verify stale-epoch (epoch=1 and epoch=2) TCP Append to restarted Peer 1
            is STILL rejected with Fenced BEFORE touching disk! *)
      List.iter
        (fun stale_ep ->
          let f_stale =
            make_test_frame ~stream ~epoch:stale_ep ~lsn:6L
              ~request_id:(Printf.sprintf "stale-tcp-%Ld" stale_ep)
              ~rev:1L ~ts:2000L ~entity_type:"order" ~key:"ord-stale"
              ~payload:"MUST_BE_REJECTED" ()
          in
          match
            Net_peer.Client.append ~host:"127.0.0.1" ~port:!port1
              ~epoch:stale_ep ~lac:5L f_stale
          with
          | Ok _ ->
              failwith
                (Printf.sprintf
                   "restarted Peer 1 MUST reject stale epoch %Ld with Fenced"
                   stale_ep)
          | Error (Net_peer.Fenced { fenced_epoch; got_epoch; _ }) ->
              check (fenced_epoch = 2L && got_epoch = stale_ep)
                "Fenced error must report fenced_epoch=2"
          | Error other ->
              failwith
                ("expected Fenced on restarted Peer 1, got "
                ^ Net_peer.string_of_peer_error other))
        [ 1L; 2L ];
      let pg1_after_stale = wait_for_ping ~port:!port1 ~timeout_s:2.0 in
      check (pg1_after_stale.durable_lsn = 5L)
        "rejected stale appends must not touch Peer 1 disk (durable_lsn stays 5)";
      Printf.printf
        "  [6] Restarted Peer 1 after SIGKILL: persisted fence.rcl STILL rejects epoch<=2 appends!\n%!";

      (* 8. Run TCP Seal(epoch=2, committed_lsn=5) on Peer 1 and Peer 3 *)
      let seal1 =
        match
          Net_peer.Client.seal ~host:"127.0.0.1" ~port:!port1 ~epoch:2L
            ~committed_lsn:5L ()
        with
        | Ok s -> s
        | Error e -> failwith ("seal Peer 1: " ^ Net_peer.string_of_peer_error e)
      in
      let seal3 =
        match
          Net_peer.Client.seal ~host:"127.0.0.1" ~port:!port3 ~epoch:2L
            ~committed_lsn:5L ()
        with
        | Ok s -> s
        | Error e -> failwith ("seal Peer 3: " ^ Net_peer.string_of_peer_error e)
      in
      check (String.equal seal1.digest_hex seal3.digest_hex)
        "Peer 1 and Peer 3 sealed BLAKE2B-256 digests at LSN 5 must match";
      check (String.length seal1.digest_hex = 64)
        "BLAKE2B-256 hex digest must be 64 hex chars";

      (* 9. Restart Peer 2 on its original dir2 (lagging at LSN 3) *)
      port2 := pick_free_port ();
      pid2 :=
        Some
          (spawn_peer ~bin ~id:"peer-2" ~dir:dir2 ~port:!port2 ~stream
             ~log_path:log2);
      let pg2_restarted = wait_for_ping ~port:!port2 ~timeout_s:5.0 in
      check (pg2_restarted.durable_lsn = 3L)
        (Printf.sprintf "restarted Peer 2 expected durable_lsn=3, got %Ld"
           pg2_restarted.durable_lsn);

      (* 10. Run TCP FetchCommitted(up_to_lsn=5) from Peer 1 and repair Peer 2! *)
      let fetched =
        match
          Net_peer.Client.fetch_committed ~host:"127.0.0.1" ~port:!port1
            ~up_to_lsn:5L ()
        with
        | Ok r -> r
        | Error e ->
            failwith
              ("fetch_committed Peer 1: " ^ Net_peer.string_of_peer_error e)
      in
      check (List.length fetched.frames = 5)
        "FetchCommitted(5) must return all 5 committed frames";
      check (String.equal fetched.digest_hex seal1.digest_hex)
        "FetchCommitted digest must match Peer 1 Seal digest";
      check
        (String.equal
           (Net_peer.compute_prefix_digest fetched.frames)
           fetched.digest_hex)
        "locally recomputed BLAKE2B-256 digest of fetched frames must match wire digest";

      (* Fence Peer 2 at epoch 2 and apply missing frames (LSN 4 & 5) in epoch 3 *)
      (match
         Net_peer.Client.fence ~host:"127.0.0.1" ~port:!port2 ~epoch:2L ()
       with
      | Ok _ -> ()
      | Error e -> failwith ("fence Peer 2: " ^ Net_peer.string_of_peer_error e));
      List.iter
        (fun (f : Frame.t) ->
          if f.Frame.lsn > pg2_restarted.durable_lsn then
            match
              Net_peer.Client.append ~host:"127.0.0.1" ~port:!port2 ~epoch:3L
                ~lac:5L f
            with
            | Ok ack ->
                check (ack.lsn = f.Frame.lsn) "repaired LSN must align exactly"
            | Error e ->
                failwith
                  ("repair append to Peer 2: " ^ Net_peer.string_of_peer_error e))
        fetched.frames;
      let seal2 =
        match
          Net_peer.Client.seal ~host:"127.0.0.1" ~port:!port2 ~epoch:3L
            ~committed_lsn:5L ()
        with
        | Ok s -> s
        | Error e -> failwith ("seal Peer 2: " ^ Net_peer.string_of_peer_error e)
      in
      check (String.equal seal2.digest_hex seal1.digest_hex)
        (Printf.sprintf
           "repaired Peer 2 BLAKE2B-256 digest (%s) MUST match Peer 1 (%s)"
           seal2.digest_hex seal1.digest_hex);

      (* 11. Verify Peer 2 now serves repaired LSN 5 via GetKey & Read, and a
             fresh epoch-3 write (LSN 6) commits across all 3 peers! *)
      (match
         Net_peer.Client.get_key ~host:"127.0.0.1" ~port:!port2
           ~entity_type:"order" ~key:"ord-5" ()
       with
      | Ok (Some f) ->
          check (f.Frame.lsn = 5L) "repaired Peer 2 GetKey must serve ord-5"
      | _ -> failwith "repaired Peer 2 GetKey failed for ord-5");
      (match
         Net_peer.Client.read ~host:"127.0.0.1" ~port:!port2 ~from_lsn:1L
           ~limit:10 ()
       with
      | Ok (clsn, frames) ->
          check (clsn = 5L && List.length frames = 5)
            "repaired Peer 2 Read must return all 5 committed frames"
      | Error e ->
          failwith ("Peer 2 Read: " ^ Net_peer.string_of_peer_error e));
      let f6 =
        make_test_frame ~stream ~epoch:3L ~lsn:6L ~request_id:"tcp-req-6-ep3"
          ~rev:1L ~ts:3000L ~entity_type:"order" ~key:"ord-6"
          ~payload:"{\"seq\":6,\"epoch\":3}" ()
      in
      (match
         Net_peer.Client.quorum_append ~peers:(make_peers ()) ~qa:2 ~epoch:3L
           ~lac:6L f6
       with
      | Ok q ->
          check (q.lsn = 6L && List.length q.acks = 3)
            "epoch-3 LSN 6 must commit across all 3 repaired TCP peers"
      | Error (err, _) ->
          failwith ("epoch-3 LSN 6 failed: " ^ Net_peer.string_of_peer_error err));
      Printf.printf
        "  [7] Repaired restarted Peer 2 via Seal + FetchCommitted: BLAKE2B-256 digest=%s (3/3 match) & epoch-3 LSN 6 committed\n%!"
        (String.sub seal2.digest_hex 0 16);
      Printf.printf
        "  [PASS] Suite B: Real 3-process loopback TCP quorum, SIGKILL, persisted fence.rcl, Seal & FetchCommitted repair\n%!")

let () =
  Printf.printf "=== UFS-DURABLE-1 Replication Verification ===\n%!";
  Printf.printf "--- Suite A: Deterministic Network-Fault Simulator ---\n%!";
  test_sim_3_vs_2_partition ();
  test_sim_partial_tail ();
  test_sim_persisted_fence_and_chaos ();
  Printf.printf "--- Suite B: Real Multi-Process 3-Peer Loopback TCP Quorum ---\n%!";
  test_real_tcp_3peer_quorum ();
  Printf.printf "ALL REPLICATION TESTS PASSED.\n%!"
