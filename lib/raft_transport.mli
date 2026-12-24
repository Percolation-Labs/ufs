(** Dedicated framed CRC32C TCP peer transport for Raft RPCs, streaming
    snapshot chunks, and follower-to-leader write forwarding.

    Each peer has an independent non-blocking sender thread and bounded queue
    so a stalled or partitioned peer never head-of-line blocks quorum
    replication or HTTP serving. *)

type peer = {
  id : Raft_core.node_id;
  host : string;
  port : int;
}

type fault_config = {
  blocked_peers : Raft_core.node_id list;
  drop_pct : int;
  dup_pct : int;
  delay_ms : int;
  paused : bool;
}

val default_faults : fault_config

type handlers = {
  on_message : Raft_core.message -> unit;
  on_manifest_req : digest:string -> (Raft_snapshot.manifest, string) result;
  on_chunk_req : segment:int -> offset:int -> length:int -> (string, string) result;
  on_forward_append : ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list;
}

type t

val start :
  self_id:Raft_core.node_id ->
  host:string ->
  port:int ->
  peers:peer list ->
  ?peer_sec:Raft_peer_sec.config ->
  handlers:handlers ->
  unit ->
  (t, string) result

val bound_port : t -> int
val list_peers : t -> peer list
val add_peer : t -> peer -> unit
val remove_peer : t -> Raft_core.node_id -> unit
val set_faults : t -> fault_config -> unit
val get_faults : t -> fault_config
val send_message : t -> Raft_core.message -> unit
val fetch_manifest :
  t -> peer_id:Raft_core.node_id -> digest:string -> (Raft_snapshot.manifest, string) result

val fetch_chunk :
  t ->
  peer_id:Raft_core.node_id ->
  segment:int ->
  offset:int ->
  length:int ->
  (string, string) result

val forward_append :
  t ->
  ?atomic:bool ->
  peer_id:Raft_core.node_id ->
  Disk_store.append_input list ->
  (Disk_store.append_outcome list, string) result

val stop : t -> unit
