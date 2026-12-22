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

type handlers = {
  on_message : Raft_core.message -> unit;
  on_manifest_req : unit -> (Raft_snapshot.manifest, string) result;
  on_chunk_req : segment:int -> offset:int -> length:int -> (string, string) result;
  on_forward_append : Disk_store.append_input list -> Disk_store.append_outcome list;
}

type t

val start :
  self_id:Raft_core.node_id ->
  host:string ->
  port:int ->
  peers:peer list ->
  handlers:handlers ->
  (t, string) result

val bound_port : t -> int
val send_message : t -> Raft_core.message -> unit
val fetch_manifest : t -> peer_id:Raft_core.node_id -> (Raft_snapshot.manifest, string) result

val fetch_chunk :
  t ->
  peer_id:Raft_core.node_id ->
  segment:int ->
  offset:int ->
  length:int ->
  (string, string) result

val forward_append :
  t ->
  peer_id:Raft_core.node_id ->
  Disk_store.append_input list ->
  (Disk_store.append_outcome list, string) result

val stop : t -> unit
