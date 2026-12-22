(* Functorized Raft_core.S conformance & network-fault test suite. *)

open Recollect
open Raft_core

module Conformance (E : Raft_core.S) = struct
  module Sim = Raft_sim.Make (E)

  let assert_true msg cond = if not cond then failwith ("ASSERT FAILED: " ^ msg)
  let ids5 = [ 1L; 2L; 3L; 4L; 5L ]

  let propose_ok c leader payload =
    match E.propose (Sim.get_node c leader).eng payload with
    | Ok () -> ()
    | Error _ -> failwith ("propose failed on leader " ^ Int64.to_string leader)

  let wait_payloads c ids expected =
    let rec loop n =
      if List.for_all (fun id -> Sim.normal_payloads (Sim.get_node c id) = expected) ids then ()
      else if n <= 0 then failwith "timed out waiting for payload convergence"
      else (
        Sim.tick_nodes c ids;
        loop (n - 1))
    in
    loop 60

  let test_election_replication_and_not_leader () =
    let c = Sim.create ids5 in
    let leader = Sim.elect_leader c ids5 in
    let follower = List.find (fun id -> id <> leader) ids5 in
    (match E.propose (Sim.get_node c follower).eng "reject-me" with
    | Error (Not_leader { leader_hint = Some h }) ->
        assert_true "leader hint matches elected leader" (h = leader)
    | _ -> failwith "expected Not_leader with leader hint on follower");
    let payloads = [ "cmd-1"; "cmd-2"; "cmd-3" ] in
    List.iter (propose_ok c leader) payloads;
    wait_payloads c ids5 payloads;
    Printf.printf "  [PASS] 5-node election, replication & Not_leader hint\n%!"

  let test_prevote_partition_immunity () =
    let c = Sim.create ids5 in
    let leader = Sim.elect_leader c ids5 in
    propose_ok c leader "before-iso";
    wait_payloads c ids5 [ "before-iso" ];
    let term_before = (E.status (Sim.get_node c leader).eng).term in
    let isolated = List.find (fun id -> id <> leader) ids5 in
    let majority = List.filter (fun id -> id <> isolated) ids5 in
    Sim.partition c [ isolated ] majority;
    for _ = 1 to 40 do
      Sim.tick_nodes c [ isolated ];
      Sim.tick_nodes c majority
    done;
    assert_true "isolated node stays Pre_candidate or Follower"
      (let r = (E.status (Sim.get_node c isolated).eng).role in
       r = Pre_candidate || r = Follower);
    Sim.heal c;
    propose_ok c leader "after-heal";
    wait_payloads c ids5 [ "before-iso"; "after-heal" ];
    let term_after = (E.status (Sim.get_node c leader).eng).term in
    assert_true "PreVote prevented term inflation/disruption on heal" (term_after = term_before);
    Printf.printf "  [PASS] PreVote prevents partitioned node from inflating term on heal\n%!"

  let test_split_brain_check_quorum_and_read_index () =
    let c = Sim.create ids5 in
    let old_leader = Sim.elect_leader c ids5 in
    propose_ok c old_leader "k1";
    wait_payloads c ids5 [ "k1" ];
    let partner = List.find (fun id -> id <> old_leader) ids5 in
    let minority = [ old_leader; partner ] in
    let majority = List.filter (fun id -> not (List.mem id minority)) ids5 in
    Sim.partition c minority majority;
    let new_leader = Sim.elect_leader c majority in
    assert_true "new leader is in majority" (List.mem new_leader majority);
    for _ = 1 to 25 do
      Sim.tick_nodes c minority;
      Sim.tick_nodes c majority
    done;
    assert_true "CheckQuorum stepped down minority old leader"
      ((E.status (Sim.get_node c old_leader).eng).role <> Leader);
    propose_ok c new_leader "k2";
    wait_payloads c majority [ "k1"; "k2" ];
    assert_true "ReadIndex succeeds on majority leader"
      (match E.read_index (Sim.get_node c new_leader).eng ~context:"r-lead" with
      | Ok () ->
          Sim.pump c ~max_steps:200;
          Sim.tick_nodes c majority;
          let st = (Sim.get_node c new_leader).wal.read_states in
          List.exists (fun rs -> rs.context = "r-lead" && rs.index >= 2L) st
      | Error _ -> false);
    let maj_follower = List.find (fun id -> id <> new_leader) majority in
    assert_true "ReadIndex succeeds on majority follower"
      (match E.read_index (Sim.get_node c maj_follower).eng ~context:"r-foll" with
      | Ok () ->
          Sim.pump c ~max_steps:200;
          Sim.tick_nodes c majority;
          let st = (Sim.get_node c maj_follower).wal.read_states in
          List.exists (fun rs -> rs.context = "r-foll" && rs.index >= 2L) st
      | Error _ -> false);
    ignore (E.read_index (Sim.get_node c old_leader).eng ~context:"r-min");
    for _ = 1 to 10 do
      Sim.tick_nodes c minority
    done;
    assert_true "minority cannot confirm ReadIndex"
      (not (List.exists (fun rs -> rs.context = "r-min") (Sim.get_node c old_leader).wal.read_states));
    Sim.heal c;
    wait_payloads c ids5 [ "k1"; "k2" ];
    Printf.printf "  [PASS] 3-vs-2 partition, CheckQuorum step-down, ReadIndex & heal\n%!"

  let test_chaos_network_and_leader_restart () =
    let c = Sim.create ids5 in
    let leader = Sim.elect_leader c ids5 in
    c.drop_pct <- 15;
    c.dup_pct <- 15;
    propose_ok c leader "c1";
    propose_ok c leader "c2";
    for _ = 1 to 25 do
      Sim.tick_all c
    done;
    Sim.restart_node c leader;
    c.drop_pct <- 0;
    c.dup_pct <- 0;
    let leader2 = Sim.elect_leader c ids5 in
    propose_ok c leader2 "c3";
    wait_payloads c ids5 [ "c1"; "c2"; "c3" ];
    Printf.printf "  [PASS] Chaos drops/dups/reorders + leader crash/restart convergence\n%!"

  let test_compaction_and_snapshot_metadata () =
    let c = Sim.create ids5 in
    let leader = Sim.elect_leader c ids5 in
    let lag = List.find (fun id -> id <> leader) ids5 in
    let active = List.filter (fun id -> id <> lag) ids5 in
    Sim.partition c [ lag ] active;
    let payloads = List.init 12 (fun i -> Printf.sprintf "snap-%d" (i + 1)) in
    List.iter (propose_ok c leader) payloads;
    wait_payloads c active payloads;
    let ln = Sim.get_node c leader in
    let snap_idx = ln.wal.applied in
    let snap_term = match Sim.wal_term ln.wal snap_idx with Ok t -> t | Error _ -> 1L in
    let meta =
      {
        index = snap_idx;
        term = snap_term;
        conf_state = ln.wal.cs;
        lineage = "cluster-lineage-001";
        committed_lsn = 12L;
        manifest_digest = "blake2b-manifest-xyz";
      }
    in
    List.iter (fun id -> Sim.compact_node c id ~meta) active;
    propose_ok c leader "post-snap";
    wait_payloads c active (payloads @ [ "post-snap" ]);
    Sim.heal c;
    let rec wait_snap n =
      let lag_node = Sim.get_node c lag in
      if
        List.exists (fun s -> s.lineage = "cluster-lineage-001" && s.committed_lsn = 12L)
          lag_node.wal.snapshots_installed
        && List.mem "post-snap" (Sim.normal_payloads lag_node)
      then ()
      else if n <= 0 then failwith "lagging follower did not install snapshot_meta and catch up"
      else (
        Sim.tick_all c;
        wait_snap (n - 1))
    in
    wait_snap 60;
    Printf.printf "  [PASS] Log compaction & metadata-only snapshot install + catch-up\n%!"

  let test_membership_learner_promote_remove () =
    let c = Sim.create ids5 in
    let leader = Sim.elect_leader c ids5 in
    propose_ok c leader "m1";
    wait_payloads c ids5 [ "m1" ];
    Sim.add_node c 6L ids5;
    let propose_cc cc =
      match E.propose_conf_change (Sim.get_node c leader).eng cc with
      | Ok () -> ()
      | Error _ -> failwith "propose_conf_change failed"
    in
    propose_cc { changes = [ Add_learner 6L ]; transition = Auto; context = "n6" };
    let rec wait_pred pred n =
      if pred () then ()
      else if n <= 0 then failwith "timed out waiting for conf change"
      else (
        Sim.tick_all c;
        wait_pred pred (n - 1))
    in
    wait_pred (fun () -> List.mem 6L (Sim.get_node c leader).wal.cs.learners) 50;
    propose_cc { changes = [ Add_voter 6L ]; transition = Auto; context = "n6-voter" };
    wait_pred (fun () -> List.mem 6L (Sim.get_node c leader).wal.cs.voters) 50;
    let to_remove = List.find (fun id -> id <> leader && id <> 6L) ids5 in
    propose_cc { changes = [ Remove_node to_remove ]; transition = Auto; context = "rm" };
    wait_pred (fun () -> not (List.mem to_remove (Sim.get_node c leader).wal.cs.voters)) 50;
    propose_ok c leader "m2";
    let survivors = List.filter (fun id -> id <> to_remove) (ids5 @ [ 6L ]) in
    wait_payloads c survivors [ "m1"; "m2" ];
    Printf.printf "  [PASS] Safe membership change: learner -> voter -> remove\n%!"

  let test_fail_closed_corrupt_storage () =
    let bad_view =
      {
        initial_state = (fun () -> Error (Storage_io "corrupt WAL"));
        entries = (fun ~lo:_ ~hi:_ ~max_bytes:_ -> Error (Storage_io "corrupt"));
        term = (fun _ -> Error (Storage_io "corrupt"));
        first_index = (fun () -> Error (Storage_io "corrupt"));
        last_index = (fun () -> Error (Storage_io "corrupt"));
        snapshot_meta = (fun ~request_index:_ ~to_node:_ -> Error (Storage_io "corrupt"));
      }
    in
    (match E.create (Sim.default_cfg 1L 0L) bad_view with
    | Error (Storage_failed (Storage_io _)) -> ()
    | _ -> failwith "expected fail-closed Storage_failed on corrupt WAL");
    Printf.printf "  [PASS] Fail-closed create on corrupt/missing WAL\n%!"

  let run_all () =
    Printf.printf "=== Raft_core.S Conformance & Fault Suite ===\n%!";
    test_election_replication_and_not_leader ();
    test_prevote_partition_immunity ();
    test_split_brain_check_quorum_and_read_index ();
    test_chaos_network_and_leader_restart ();
    test_compaction_and_snapshot_metadata ();
    test_membership_learner_promote_remove ();
    test_fail_closed_corrupt_storage ();
    Printf.printf "ALL RAFT_CORE CONFORMANCE TESTS PASSED.\n%!"
end

module Run_raft_rs = Conformance (Raft_rs)

let () = Run_raft_rs.run_all ()
