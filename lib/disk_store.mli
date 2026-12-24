(** Durable single-node on-disk record store (UFS-DURABLE-1 / UFS-COMMIT-1).

    Manages an atomic metadata file ([meta.rcl]) and an append-only RCL1 segment
    log ([seg-00000001.rcl]) with length-prefixed CRC32C-checked entries,
    chained frame integrity, committed-frontier batch commits, durable retry
    identity, capacity admission control, and exact torn-tail recovery. *)

type t
(** Caller-serialized handle; do not share concurrent operations or use across
    fork. Forked children must open their own handle, which refuses while parent
    owns it. *)

type receipt = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
  rev : int64;
  commit_ts_ms : int64;
  deduplicated : bool;
}

type append_input = {
  request_id : string;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : Frame.kind;
  schema : string;  (** Required versioned schema identity (UFS-PROV-1). *)
  author : string;  (** Required asserting principal, as declared. *)
  basis : Frame.cursor list;  (** Declared read basis; [[]] if none. *)
  refs : Frame.ref_edge list;
  payload : string;
  expected_rev : int64 option;
  expected_lsn : int64 option;
}

type append_outcome =
  | Committed of receipt
  | Rejected of string
  | Unresolved of { request_id : string; reason : string }

type recovery_report = {
  recovered_records : int;
  recovered_lsn : int64;
  truncated_bytes : int;
  valid_end_offset : int;
}

type stats = {
  lineage : string;
  stream : string;
  epoch : int64;
  committed_lsn : int64;
  record_count : int;
  disk_bytes : int;
  truncated_bytes_on_open : int;
  segment_path : string;
}

type key_summary = {
  entity_type : string;
  key : string;
  latest_rev : int64;
  latest_lsn : int64;
}

val open_store :
  dir:string ->
  ?max_bytes:int ->
  ?stream:string ->
  ?lineage:string ->
  ?max_segment_bytes:int ->
  ?max_retry_entries:int ->
  ?max_hot_segments:int ->
  unit ->
  (t, string) result
(** Open or initialize a durable store under [dir]. Creates [dir] if missing,
    replays all metadata-listed numbered RCL1 segments, truncates any bytes
    beyond the durable committed byte frontier; corrupt committed bytes fail
    without modifying files. Legacy logs require full validation before
    migration, and rebuilds in-memory keydir, LSN index, and retry identity
    table. [max_segment_bytes] defaults to 64 MiB and must be at least 8;
    records unable to fit with framing/header are rejected. Rolling occurs
    between records. [max_bytes] includes all committed segment headers. *)

val append : t -> append_input -> append_outcome
(** Append a single record durably (segment sync followed by atomic metadata
    publication and directory sync). Identical retries return
    [Committed { receipt with deduplicated = true }] with zero disk writes;
    conflicting payload retries return [Rejected]. Missing schema or author, or
    an invalid basis cursor, is [Rejected] before any write. *)

val append_batch : t -> ?atomic:bool -> append_input list -> append_outcome list
(** Append a batch sequentially with one descriptor/sync per touched segment,
    followed by one atomic extent-vector publication. Handles intra-batch and
    cross-batch deduplication, payload conflict detection, conditional
    [expected_rev]/[expected_lsn] checks, and capacity admission cleanly;
    returns outcomes in input order. When [atomic] is [true] (default [false]),
    any rejection or capacity refusal aborts the entire batch with zero writes
    and returns [Rejected] for every slot. *)

val apply_raft_batch :
  t ->
  ?atomic:bool ->
  raft_index:int64 ->
  raft_term:int64 ->
  append_input list ->
  append_outcome list
(** Deterministically apply a committed Raft entry (or no-op [[]]) using
    [raft_term] as the frame epoch, rejecting missing [request_id], and
    persisting [(raft_index, raft_term)] atomically inside [meta.rcl]. *)

val applied_raft_cursor : t -> int64 * int64
(** Last durably applied [(applied_raft_index, applied_raft_term)]. *)

val segment_extents : t -> int list
(** Committed byte extent for each segment [1..N] in order. *)

val get_key : t -> entity_type:string -> key:string -> Frame.t option
(** O(1) lookup of the latest committed frame for [(entity_type, key)]. *)

val history_walk :
  t -> entity_type:string -> key:string -> limit:int -> Frame.t list
(** O(k) backward history walk via [prev_key_lsn], newest first, up to [limit]
    frames. *)

val key_frames : t -> entity_type:string -> key:string -> Frame.t list
(** O(k) collection of all committed frames for [(entity_type, key)] via
    [prev_key_lsn], plus any committed [Frame.Retract] frames targeting them
    (transitively), in ascending LSN order — suitable for O(k) single-key
    bitemporal reconstruction. *)

val list_keys :
  ?entity_type:string -> ?prefix:string -> ?limit:int -> t -> key_summary list
(** Scan keys from the in-memory keydir without reading payloads, optionally
    filtered by [entity_type] and key [prefix], sorted by [(entity_type, key)]
    and capped at [limit]. *)

val committed_frames : t -> Frame.t list
(** All committed frames in ascending LSN order. *)

val replay : t -> after_lsn:int64 -> limit:int -> Frame.t list
(** Replay up to [limit] committed frames with [lsn > after_lsn] in ascending
    LSN order. *)

val verify_disk : t -> (int * int64 * string, string) result
(** Re-read all committed segments directly from disk, verify every entry
    CRC32C, frame encoding, CRC chain, and monotonic LSN, and return
    [(record_count, last_lsn, blake2b_256_hex)]. *)

val recovery_report : t -> recovery_report
(** Report describing recovery work performed when the store was opened. *)

val stats : t -> stats
(** Snapshot of store identity, committed frontier, record count, and disk
    usage. *)

val close : t -> unit
(** Close the descriptor and release ownership without rewriting metadata.
    Idempotent. *)

(** UFS-RECOVER-1: persistence failures fence writes until reopen. Close never
    republishes an older frontier. UFS-OWNER-1: ownership lasts until close.
    Scoped size exception (owner recovery): legacy append planning, verify_disk,
    and query functions remain in disk_store pending separate decomposition; new
    I/O, metadata and recovery boundaries are isolated and regression checked.
*)

val sealed_segments : t -> Disk_segment_index.t list
(** Immutable committed segments only; active segment is excluded. *)

val segment_frames : t -> segment:int -> (Frame.t list, string) result
(** Verify committed disk contents and sealed index before export. *)

val frames_at : t -> valid_at:int64 -> Frame.t list
(** Conservative temporal candidates. References or retractions force full
    history to preserve dependency resolution; ordinary independent records use
    sealed bounds. *)

val head_frames_if_fast : t -> Frame.t list option
(** When the store has no retractions and no bounded [valid_to_ms] intervals,
    returns the in-memory latest frame per key ([keydir]) which is exact for
    [(known_at = committed_lsn, valid_at = Int64.max_int)] reconstruction. *)

val save_keydir_snap : t -> unit
(** Persist a clean derived [keydir.snap] sidecar for tiered stores so even
    subsequent [SIGKILL] crashes recover in sub-second delta-tail time. *)
