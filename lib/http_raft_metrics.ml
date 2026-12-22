(* Prometheus text metrics and /ready responses for Raft and single-node stores. *)

open Http_types
open Http_json
open Http_response

let role_to_string = function
  | Raft_core.Leader -> "leader"
  | Raft_core.Follower -> "follower"
  | Raft_core.Candidate -> "candidate"
  | Raft_core.Pre_candidate -> "pre_candidate"

let text_metrics body =
  { status = 200; reason = "OK"; content_type = "text/plain; version=0.0.4; charset=utf-8"; body }

let single_node_ready store =
  let st = Disk_store.stats store in
  json_response
    (JObject
       [
         ("ready", JBool true);
         ("mode", JString "single");
         ("lineage", JString st.lineage);
         ("committed_lsn", JInt st.committed_lsn);
         ("record_count", JInt (Int64.of_int st.record_count));
       ])

let single_node_metrics store =
  let st = Disk_store.stats store in
  let b = Buffer.create 512 in
  let add fmt = Printf.kbprintf (fun _ -> Buffer.add_char b '\n') b fmt in
  add "# HELP recollect_up Whether the Recollect HTTP server is running.";
  add "# TYPE recollect_up gauge";
  add "recollect_up 1";
  add "# HELP recollect_store_committed_lsn Latest durable committed LSN.";
  add "# TYPE recollect_store_committed_lsn gauge";
  add "recollect_store_committed_lsn %Ld" st.committed_lsn;
  add "# HELP recollect_store_records Total committed records in the store.";
  add "# TYPE recollect_store_records gauge";
  add "recollect_store_records %d" st.record_count;
  add "# HELP recollect_store_disk_bytes Committed bytes on disk.";
  add "# TYPE recollect_store_disk_bytes gauge";
  add "recollect_store_disk_bytes %d" st.disk_bytes;
  text_metrics (Buffer.contents b)

let raft_ready ~ready_res ~status =
  let leader = match status.Http_raft_types.leader with Some id -> JInt id | None -> JNull in
  match ready_res with
  | Ok () ->
      json_response
        (JObject
           [
             ("ready", JBool true);
             ("mode", JString "raft");
             ("node_id", JInt status.node_id);
             ("role", JString (role_to_string status.role));
             ("leader", leader);
             ("term", JInt status.term);
             ("commit", JInt status.commit);
             ("applied", JInt status.applied);
             ("committed_lsn", JInt status.committed_lsn);
           ])
  | Error reason ->
      json_response ~status:503 ~reason:"Service Unavailable"
        (JObject
           [
             ("ready", JBool false);
             ("mode", JString "raft");
             ("node_id", JInt status.node_id);
             ("role", JString (role_to_string status.role));
             ("leader", leader);
             ("term", JInt status.term);
             ("reason", JString reason);
           ])

let raft_metrics (st : Http_raft_types.full_status) =
  let b = Buffer.create 1024 in
  let add fmt = Printf.kbprintf (fun _ -> Buffer.add_char b '\n') b fmt in
  let lid = Option.value st.leader ~default:0L in
  let role_val r = if st.role = r then 1 else 0 in
  add "# HELP recollect_up Whether the Recollect node is running.";
  add "# TYPE recollect_up gauge";
  add "recollect_up{node_id=\"%Ld\"} 1" st.node_id;
  add "# HELP recollect_raft_role One-hot Raft role for this node.";
  add "# TYPE recollect_raft_role gauge";
  add "recollect_raft_role{node_id=\"%Ld\",role=\"leader\"} %d" st.node_id (role_val Raft_core.Leader);
  add "recollect_raft_role{node_id=\"%Ld\",role=\"follower\"} %d" st.node_id (role_val Raft_core.Follower);
  add "recollect_raft_role{node_id=\"%Ld\",role=\"candidate\"} %d" st.node_id (role_val Raft_core.Candidate);
  add "recollect_raft_role{node_id=\"%Ld\",role=\"pre_candidate\"} %d" st.node_id (role_val Raft_core.Pre_candidate);
  add "# TYPE recollect_raft_term gauge";
  add "recollect_raft_term{node_id=\"%Ld\"} %Ld" st.node_id st.term;
  add "# TYPE recollect_raft_leader_id gauge";
  add "recollect_raft_leader_id{node_id=\"%Ld\"} %Ld" st.node_id lid;
  add "# TYPE recollect_raft_commit_index gauge";
  add "recollect_raft_commit_index{node_id=\"%Ld\"} %Ld" st.node_id st.commit;
  add "# TYPE recollect_raft_applied_index gauge";
  add "recollect_raft_applied_index{node_id=\"%Ld\"} %Ld" st.node_id st.applied;
  add "# TYPE recollect_raft_wal_first_index gauge";
  add "recollect_raft_wal_first_index{node_id=\"%Ld\"} %Ld" st.node_id st.wal_first_index;
  add "# TYPE recollect_raft_wal_last_index gauge";
  add "recollect_raft_wal_last_index{node_id=\"%Ld\"} %Ld" st.node_id st.wal_last_index;
  add "# TYPE recollect_raft_snapshot_index gauge";
  add "recollect_raft_snapshot_index{node_id=\"%Ld\"} %Ld" st.node_id st.snapshot_index;
  add "# TYPE recollect_raft_voters gauge";
  add "recollect_raft_voters{node_id=\"%Ld\"} %d" st.node_id (List.length st.voters);
  add "# TYPE recollect_raft_learners gauge";
  add "recollect_raft_learners{node_id=\"%Ld\"} %d" st.node_id (List.length st.learners);
  add "# TYPE recollect_raft_peers gauge";
  add "recollect_raft_peers{node_id=\"%Ld\"} %d" st.node_id (List.length st.peers);
  add "# TYPE recollect_raft_leader_changes_total counter";
  add "recollect_raft_leader_changes_total{node_id=\"%Ld\"} %d" st.node_id st.leader_changes;
  add "# TYPE recollect_raft_proposals_total counter";
  add "recollect_raft_proposals_total{node_id=\"%Ld\",outcome=\"ok\"} %d" st.node_id st.proposals_ok;
  add "recollect_raft_proposals_total{node_id=\"%Ld\",outcome=\"error\"} %d" st.node_id st.proposals_failed;
  add "# TYPE recollect_raft_read_barriers_total counter";
  add "recollect_raft_read_barriers_total{node_id=\"%Ld\",outcome=\"ok\"} %d" st.node_id st.reads_ok;
  add "recollect_raft_read_barriers_total{node_id=\"%Ld\",outcome=\"error\"} %d" st.node_id st.reads_failed;
  add "# TYPE recollect_raft_snapshots_total counter";
  add "recollect_raft_snapshots_total{node_id=\"%Ld\",direction=\"exported\"} %d" st.node_id st.snapshots_exported;
  add "recollect_raft_snapshots_total{node_id=\"%Ld\",direction=\"installed\"} %d" st.node_id st.snapshots_installed;
  add "# TYPE recollect_store_committed_lsn gauge";
  add "recollect_store_committed_lsn{node_id=\"%Ld\"} %Ld" st.node_id st.committed_lsn;
  add "# TYPE recollect_store_records gauge";
  add "recollect_store_records{node_id=\"%Ld\"} %d" st.node_id st.record_count;
  add "# TYPE recollect_store_disk_bytes gauge";
  add "recollect_store_disk_bytes{node_id=\"%Ld\"} %d" st.node_id st.disk_bytes;
  add "# TYPE recollect_raft_fault_paused gauge";
  add "recollect_raft_fault_paused{node_id=\"%Ld\"} %d" st.node_id (if st.faults.paused then 1 else 0);
  add "# TYPE recollect_raft_fault_drop_pct gauge";
  add "recollect_raft_fault_drop_pct{node_id=\"%Ld\"} %d" st.node_id st.faults.drop_pct;
  add "# TYPE recollect_raft_fault_delay_ms gauge";
  add "recollect_raft_fault_delay_ms{node_id=\"%Ld\"} %d" st.node_id st.faults.delay_ms;
  add "# TYPE recollect_raft_fault_blocked_peers gauge";
  add "recollect_raft_fault_blocked_peers{node_id=\"%Ld\"} %d" st.node_id (List.length st.faults.blocked_peers);
  text_metrics (Buffer.contents b)
