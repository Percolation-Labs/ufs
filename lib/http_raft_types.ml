(* Shared status type for Http_raft and Http_raft_metrics. *)

type full_status = {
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
