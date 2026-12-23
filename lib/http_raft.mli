(** HTTP control, OpenTelemetry (OTLP JSON), and fault-injection endpoints
    under [/v1/raft/*], [/v1/otel/*], and [/ready]. *)

type full_status = Http_raft_types.full_status = {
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

type ops = {
  full_status : unit -> full_status;
  ready_check : unit -> (unit, string) result;
  otel_traces : unit -> Http_json.json;
  transfer_leader : target_id:Raft_core.node_id -> (unit, string) result;
  drain : ?timeout_ms:int -> unit -> (Raft_core.node_id option, string) result;
  trigger_snapshot : unit -> (Raft_core.snapshot_meta, string) result;
  propose_conf_change :
    action:[ `Add_learner | `Add_voter | `Remove_node ] ->
    node_id:Raft_core.node_id ->
    host:string option ->
    raft_port:int option ->
    (Raft_core.conf_state, string) result;
  set_faults : Raft_transport.fault_config -> (Raft_transport.fault_config, string) result;
  get_faults : unit -> Raft_transport.fault_config;
  fault_api_enabled : unit -> bool;
}

val handle : ops -> Http_types.request -> Http_types.response option
(** Dispatch [/ready], [/v1/otel/metrics], [/v1/otel/traces], [/v1/raft/status],
    [/v1/raft/transfer-leader], [/v1/raft/drain], [/v1/raft/snapshot],
    [/v1/raft/conf-change], and [/v1/raft/faults]. *)
