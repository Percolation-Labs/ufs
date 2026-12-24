(** Live single-binary Raft-replicated UFS node (UFS-RAFT-1 .. UFS-RAFT-4).

    Combines {!Raft_rs} ({!Raft_core.S}), {!Raft_wal}, {!Disk_store},
    {!Raft_snapshot}, and {!Raft_transport} into one replicated state machine
    with linearizable [ReadIndex] barriers, transparent follower write
    forwarding (falling back to [Unresolved] / HTTP 503, never 3xx/4xx),
    streaming sealed-segment snapshots, and automatic WAL compaction. *)

type t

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

val start :
  node_id:Raft_core.node_id ->
  lineage:string ->
  stream:string ->
  dir:string ->
  host:string ->
  raft_port:int ->
  peers:Raft_transport.peer list ->
  ?max_bytes:int ->
  ?max_segment_bytes:int ->
  ?max_retry_entries:int ->
  ?max_hot_segments:int ->
  ?compact_after:int ->
  ?fault_api_enabled:bool ->
  ?tick_ms:int ->
  ?election_ticks:int ->
  ?heartbeat_ticks:int ->
  ?write_timeout_ms:int ->
  ?read_timeout_ms:int ->
  ?peer_sec:Raft_peer_sec.config ->
  ?otel_endpoint:string ->
  ?otel_interval_ms:int ->
  unit ->
  (t, string) result

val raft_port : t -> int
val status : t -> Raft_core.status
val full_status : t -> full_status
val is_draining : t -> bool
val drain : ?timeout_ms:int -> t -> (Raft_core.node_id option, string) result
val transfer_leader : t -> target_id:Raft_core.node_id -> (unit, string) result
val trigger_snapshot : t -> (Raft_core.snapshot_meta, string) result

val propose_conf_change :
  t ->
  action:[ `Add_learner | `Add_voter | `Remove_node ] ->
  node_id:Raft_core.node_id ->
  host:string option ->
  raft_port:int option ->
  (Raft_core.conf_state, string) result

val set_faults : t -> Raft_transport.fault_config -> (Raft_transport.fault_config, string) result
val get_faults : t -> Raft_transport.fault_config
val fault_api_enabled : t -> bool
val append : t -> Disk_store.append_input -> Disk_store.append_outcome
val append_batch : t -> ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list
val read_barrier : t -> (unit, string) result
val verify : t -> (int * int64 * string, string) result
val with_store : t -> (Disk_store.t -> 'a) -> 'a
val store : t -> Disk_store.t
val backend : t -> Http_types.backend
val stop : t -> unit
