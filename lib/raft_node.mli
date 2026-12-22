(** Live single-binary Raft-replicated UFS node (UFS-RAFT-1 .. UFS-RAFT-4).

    Combines {!Raft_rs} ({!Raft_core.S}), {!Raft_wal}, {!Disk_store},
    {!Raft_snapshot}, and {!Raft_transport} into one replicated state machine
    with linearizable [ReadIndex] barriers, transparent follower write
    forwarding (falling back to [Unresolved] / HTTP 503, never 3xx/4xx),
    streaming sealed-segment snapshots, and automatic WAL compaction. *)

type t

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
  ?compact_after:int ->
  unit ->
  (t, string) result

val raft_port : t -> int
val status : t -> Raft_core.status
val append : t -> Disk_store.append_input -> Disk_store.append_outcome
val append_batch : t -> Disk_store.append_input list -> Disk_store.append_outcome list
val read_barrier : t -> (unit, string) result
val verify : t -> (int * int64 * string, string) result
val with_store : t -> (Disk_store.t -> 'a) -> 'a
val store : t -> Disk_store.t
val backend : t -> Http_types.backend
val stop : t -> unit
