(** Pure OCaml durable Raft WAL and state storage (UFS-RAFT-4).

    Persists [HardState], [ConfState], [snapshot_meta], and framed CRC32C Raft
    log entries under [<dir>/raft/] using atomic temp-file + [fsync] + rename +
    directory [fsync]. Fails closed on missing or corrupt WAL files so a node
    never silently rejoins an active cluster as an empty voter. *)

type t

val open_wal :
  dir:string ->
  initial_voters:Raft_core.node_id list ->
  unit ->
  (t, string) result
(** Open or initialize a durable Raft WAL under [dir]. Creates [dir] if empty.
    Fails closed if state/log files are partially missing, header magic or
    CRC32C fails, or entries at or below [hard_state.commit] are corrupt. Any
    strictly uncommitted torn tail beyond [hard_state.commit] is truncated. *)

val log_view : t -> Raft_core.log_view
(** Read-only {!Raft_core.log_view} backed by this WAL. *)

val hard_state : t -> Raft_core.hard_state
val conf_state : t -> Raft_core.conf_state
val snapshot_meta : t -> Raft_core.snapshot_meta option
val first_index : t -> Raft_core.index
val last_index : t -> Raft_core.index

val persist :
  t ->
  hard_state:Raft_core.hard_state option ->
  entries:Raft_core.entry list ->
  snapshot:Raft_core.snapshot_meta option ->
  conf_state:Raft_core.conf_state option ->
  sync:bool ->
  (Raft_core.index * Raft_core.term, string) result
(** Durably persist ready outputs and return [(last_index, last_term)]. When
    [sync = true], both log and state files are [fsync]ed before returning. *)

val compact : t -> snapshot:Raft_core.snapshot_meta -> (unit, string) result
(** Atomically compact Raft log entries [<= snapshot.index] and record
    [snapshot] as the new WAL base. *)

val close : t -> unit
