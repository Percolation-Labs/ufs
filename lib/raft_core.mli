(** Pure, sans-I/O Raft consensus engine surface (UFS-RAFT-1 .. UFS-RAFT-4).

    This interface isolates consensus state transitions from all host I/O,
    storage, framing, transport, FFI and runtime details. Today it is fulfilled
    by a private adapter over [tikv/raft-rs] ([RawNode]); in the future a pure
    OCaml implementation can replace that adapter behind {!S} with zero changes
    to [Disk_store], Raft WAL persistence, peer transport, HTTP handlers, or
    the deterministic conformance and fault-injection test suite.

    Boundary invariants:
    - No Rust, C, FFI, Protobuf, socket or [Disk_store] types cross this seam.
    - All inputs and outputs are plain OCaml values; the engine performs no
      disk I/O, network I/O, threading or wall-clock reads.
    - Snapshots cross this seam as metadata only ({!snapshot_meta}); streaming
      of immutable sealed RCL1 segments happens strictly in OCaml above {!S}.
    - Any implementation of {!S} must pass the shared deterministic trace,
      [PreVote]/[CheckQuorum], [ReadIndex], snapshot-metadata and membership
      conformance suite. *)

type node_id = int64
(** Strictly positive cluster member identifier ([> 0L]). *)

type term = int64
(** Non-negative Raft election term ([>= 0L]). *)

type index = int64
(** Non-negative Raft log index ([>= 0L]). *)

type role =
  | Follower
  | Pre_candidate
  | Candidate
  | Leader

type conf_state = {
  voters : node_id list;
  learners : node_id list;
  voters_outgoing : node_id list;
  learners_next : node_id list;
  auto_leave : bool;
}
(** Current voting and learner configuration, including joint-consensus
    transition state ([voters_outgoing] non-empty while leaving a joint
    configuration). *)

type conf_change_kind =
  | Add_voter of node_id
  | Add_learner of node_id
  | Remove_node of node_id

type conf_change_transition =
  | Auto
  | Joint_explicit
  | Joint_implicit

type conf_change = {
  changes : conf_change_kind list;
  transition : conf_change_transition;
  context : string;  (** Opaque host correlation bytes (e.g. peer endpoints). *)
}

type hard_state = {
  term : term;
  vote : node_id option;
  commit : index;
}
(** Durable consensus state that must be [fsync]ed before sending any message
    in {!ready.persisted_messages}. *)

type entry_kind =
  | Normal of string
      (** Canonical encoded UFS append/batch command, or [""] for a leader
          election no-op. Opaque to {!S}. *)
  | Conf_change of conf_change

type entry = {
  term : term;
  index : index;
  kind : entry_kind;
}

type snapshot_meta = {
  index : index;
  term : term;
  conf_state : conf_state;
  lineage : string;
  committed_lsn : int64;
  manifest_digest : string;
}
(** Metadata-only snapshot descriptor. Actual sealed RCL1 segment bytes are
    streamed and verified by the OCaml transport/storage layer out of band. *)

type message_kind =
  | Request_pre_vote of { last_log_term : term; last_log_index : index }
  | Request_pre_vote_resp of { rejected : bool }
  | Request_vote of {
      last_log_term : term;
      last_log_index : index;
      force : bool;  (** Set after [Timeout_now] leadership transfer. *)
    }
  | Request_vote_resp of { rejected : bool }
  | Append_entries of {
      prev_log_term : term;
      prev_log_index : index;
      entries : entry list;
      leader_commit : index;
    }
  | Append_entries_resp of {
      match_index : index;
      rejected : bool;
      reject_hint_index : index;
      reject_hint_term : term;
    }
  | Heartbeat of { context : string }
  | Heartbeat_resp of { context : string }
  | Read_index_req of { context : string }
  | Read_index_resp of { index : index; context : string }
  | Install_snapshot of { meta : snapshot_meta }
  | Timeout_now

type message = {
  from_node : node_id;
  to_node : node_id;
  term : term;
  kind : message_kind;
}
(** Logical peer message encoded by UFS's framed CRC32C TCP transport or
    delivered directly by the deterministic network fault simulator. *)

type storage_error =
  | Compacted
  | Unavailable
  | Snapshot_temporarily_unavailable
  | Storage_io of string

type log_view = {
  initial_state : unit -> (hard_state * conf_state, storage_error) result;
  entries :
    lo:index -> hi:index -> max_bytes:int -> (entry list, storage_error) result;
  term : index -> (term, storage_error) result;
  first_index : unit -> (index, storage_error) result;
  last_index : unit -> (index, storage_error) result;
  snapshot_meta :
    request_index:index ->
    to_node:node_id ->
    (snapshot_meta, storage_error) result;
}
(** Read-only view of the host's durable Raft WAL and snapshot metadata.
    Missing or corrupt WAL state must fail closed during initialization rather
    than returning an empty initial state for an existing voter. *)

type read_only_option =
  | Safe
  | Lease_based

type config = {
  id : node_id;
  election_tick : int;
  heartbeat_tick : int;
  applied : index;
  max_size_per_msg : int;
  max_inflight_msgs : int;
  pre_vote : bool;
  check_quorum : bool;
  read_only : read_only_option;
}
(** Production UFS deployments require [pre_vote = true], [check_quorum = true]
    and [read_only = Safe] (UFS-RAFT-3 / UFS-RAFT-4). *)

type soft_state = {
  leader : node_id option;
  role : role;
}

type read_state = {
  index : index;
  context : string;
}
(** Confirmed linearizable read barrier: once local [applied_raft_index >= index]
    the caller identified by [context] may read [Disk_store]. *)

type ready = {
  soft_state : soft_state option;
  hard_state : hard_state option;
  read_states : read_state list;
  entries : entry list;
  snapshot : snapshot_meta option;
  committed_entries : entry list;
  messages : message list;
      (** Messages the leader may pipeline before local persistence completes. *)
  persisted_messages : message list;
      (** Messages that MUST NOT be sent until [hard_state], [entries] and
          [snapshot] are durably persisted. *)
  must_sync : bool;
}

type advance_ack = {
  persisted_index : index;
  persisted_term : term;
  applied_index : index;
}
(** Host confirmation of what was actually persisted to the Raft WAL and
    durably applied to [Disk_store] / [Disk_meta.t] before advancing. *)

type status = {
  id : node_id;
  role : role;
  leader : node_id option;
  term : term;
  commit : index;
  applied : index;
}

type error =
  | Invalid_config of string
  | Not_leader of { leader_hint : node_id option }
  | Proposal_dropped of string
  | Conf_change_in_progress
  | Storage_failed of storage_error
  | Step_rejected of string

(** Swappable sans-I/O Raft consensus engine contract.

    Host event loop per cycle:
    1. Feed incoming {!step}, {!tick}, {!propose}, {!propose_conf_change} and
       {!read_index} inputs.
    2. When {!has_ready} is true, pull {!ready}.
    3. Optionally send [messages] immediately (leader pipelining).
    4. Durably persist [hard_state], [entries] and any installed [snapshot]
       metadata (with [fsync] when [must_sync] is true).
    5. Send [persisted_messages].
    6. Apply [committed_entries] deterministically to [Disk_store], updating
       [(applied_raft_index, applied_raft_term)] atomically in [Disk_meta.t],
       and call {!apply_conf_change} for each committed [Conf_change] entry.
    7. Release waiters whose [read_states] satisfy [applied_raft_index >= index].
    8. Call {!advance} with the exact persisted and applied positions. *)
module type S = sig
  type t

  val create : config -> log_view -> (t, error) result
  val tick : t -> unit
  val step : t -> message -> (unit, error) result
  val propose : t -> string -> (unit, error) result
  val propose_conf_change : t -> conf_change -> (unit, error) result
  val apply_conf_change : t -> conf_change -> (conf_state, error) result
  val read_index : t -> context:string -> (unit, error) result
  val transfer_leader : t -> transferee:node_id -> unit
  val report_unreachable : t -> node_id -> unit
  val report_snapshot : t -> to_node:node_id -> ok:bool -> unit
  val has_ready : t -> bool
  val ready : t -> ready
  val advance : t -> advance_ack -> unit
  val status : t -> status
end
