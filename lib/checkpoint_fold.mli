(** Checkpoint-accelerated incremental bitemporal fold, retention coverage, and
    NDJSON relational export. *)

type coverage =
  | Complete
  | Limited of { reason : string; min_retained_lsn : int64 }

type retention_policy = {
  min_retained_lsn : int64;
  omitted_lsns : int64 list;
}

val reconstruct_from_checkpoint :
  Checkpoint_codec.checkpoint ->
  Frame.t list ->
  store:Disk_store.t ->
  retraction_policy:Reconstruct.retraction_policy ->
  known_at:int64 ->
  valid_at:int64 ->
  Reconstruct.snapshot

val compute_coverage :
  ?retention:retention_policy -> known_at:int64 -> Disk_store.t -> coverage

val delta_retracts_pre_checkpoint : cursor_lsn:int64 -> Frame.t list -> bool
val export_ndjson : Reconstruct.snapshot -> string
