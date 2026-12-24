(** Explicit bitemporal retention boundary ([min_retained_lsn]) and safe
    sealed-segment GC planning with CRC32C-verified persistence (Track 3). *)

type policy = {
  max_segments : int option;
  max_bytes : int option;
  min_keep_lsn : int64;
      (** Segments with [last_lsn >= min_keep_lsn] are never evicted. Pass
          [Int64.max_int] when only [max_segments]/[max_bytes] and backup /
          checkpoint / Raft watermarks should govern eviction. *)
}

type state = {
  min_retained_lsn : int64;
  pruned_segments : int list;
  verified_backup_lsn : int64;
  checkpoint_lsn : int64;
  updated_at_ms : int64;
}

type coverage_error = {
  min_retained_lsn : int64;
  requested_known_at : int64;
  reason : string;
}

type plan = {
  eligible_segments : Disk_segment_index.t list;
  new_min_retained_lsn : int64;
  bytes_reclaimable : int;
  safe_watermark_lsn : int64;
}

val retention_path : dir:string -> string
(** Canonical on-disk path [<dir>/retention.rcl]. *)

val save_state : dir:string -> state -> (unit, string) result
(** Atomically write a CRC32C-checked [retention.rcl] file under [dir]. *)

val load_state : dir:string -> (state, string) result
(** Read and CRC32C-verify [retention.rcl]. Returns an empty default state
    ([min_retained_lsn = 0L]) when absent; fails closed on corruption. *)

val plan_gc :
  dir:string ->
  Disk_store.t ->
  policy:policy ->
  verified_backup_lsn:int64 ->
  ?raft_compacted_lsn:int64 ->
  unit ->
  (plan, string) result
(** Compute a safe sealed-segment GC plan. Never evicts any segment whose
    [last_lsn > verified_backup_lsn], [> raft_compacted_lsn] (if provided),
    [>= policy.min_keep_lsn], or without a durable {!Checkpoint} in [dir] at or
    above that segment's [last_lsn] (protecting open-ended [valid_to_ms = None]
    assertions). Always keeps the active segment and honors [max_segments] and
    [max_bytes]. *)

val record_pruned :
  dir:string ->
  plan ->
  verified_backup_lsn:int64 ->
  checkpoint_lsn:int64 ->
  (state, string) result
(** Record the pruned segments and updated [min_retained_lsn] atomically in
    [retention.rcl]. *)

val check_coverage : dir:string -> known_at:int64 -> (unit, coverage_error) result
(** Fail closed with [Error coverage_error] whenever
    [min_retained_lsn > 0L && known_at < min_retained_lsn] (or if
    [retention.rcl] is unreadable/corrupt). *)

val check_retraction_target : dir:string -> target_lsn:int64 -> string option
(** Return [Some warning] when a [Retract target_lsn] targets an LSN strictly
    below [min_retained_lsn] (or when [retention.rcl] is unreadable). *)
