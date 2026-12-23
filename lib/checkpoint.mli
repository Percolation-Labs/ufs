(** Durable CRC32C-checked bitemporal checkpoints, retention-aware coverage
    reporting, and NDJSON relational export (UFS-VIEW-1). *)

type coverage =
  | Complete
  | Limited of { reason : string; min_retained_lsn : int64 }

type retention_policy = {
  min_retained_lsn : int64;
  omitted_lsns : int64 list;
}

type checkpoint = {
  lineage : string;
  stream : string;
  cursor_lsn : int64;
  projector_version : string;
  valid_at : int64 option;
  retraction_policy : Reconstruct.retraction_policy;
  canonical_hash : string;
  rows : Reconstruct.rel_row list;
}

val checkpoint_path : dir:string -> lsn:int64 -> string
(** Canonical on-disk checkpoint path [<dir>/checkpoints/ckpt-<lsn>.rcl]. *)

val save :
  dir:string ->
  ?valid_at:int64 ->
  ?retraction_policy:Reconstruct.retraction_policy ->
  Disk_store.t ->
  (checkpoint, string) result
(** Materialize and atomically persist (tmp + [Unix.fsync] + [Unix.rename] +
    directory fsync) a CRC32C-checked binary checkpoint at the store's current
    committed LSN. *)

val load_file : string -> (checkpoint, string) result
(** Read, CRC32C-verify, and decode a checkpoint binary file from disk. *)

val list : dir:string -> checkpoint list
(** Enumerate all valid, CRC32C-verified checkpoints under [<dir>/checkpoints],
    ordered ascending by [cursor_lsn]. Missing directory returns [[]]. *)

val prune : dir:string -> keep:int -> int
(** Keep the newest [max 1 keep] valid [ckpt-<lsn>.rcl] files under
    [<dir>/checkpoints] (by descending LSN from filename), safely unlinking
    older [ckpt-*.rcl] files (ignoring [ENOENT]), and return the number of
    removed files. *)

val load_latest :
  dir:string ->
  lineage:string ->
  stream:string ->
  projector_version:string ->
  max_lsn:int64 ->
  valid_at:int64 option ->
  retraction_policy:Reconstruct.retraction_policy ->
  checkpoint option
(** Find the highest-[cursor_lsn] valid checkpoint with [cursor_lsn <= max_lsn]
    whose [lineage], [stream], [projector_version], [valid_at], and
    [retraction_policy] all match exactly. *)

val reconstruct_with_checkpoint :
  dir:string ->
  ?retention:retention_policy ->
  ?retraction_policy:Reconstruct.retraction_policy ->
  known_at:int64 ->
  valid_at:int64 ->
  Disk_store.t ->
  Reconstruct.snapshot * coverage * bool
(** Reconstruct a bitemporal snapshot at [(known_at, valid_at)], returning
    [(snapshot, coverage, used_checkpoint)].

    Uses a persisted checkpoint only when [lineage], [stream],
    [projector_version], [retraction_policy], and [valid_at] match AND no delta
    frame in [(ckpt.cursor_lsn, known_at]] is a [Frame.Retract] targeting a
    pre-checkpoint LSN; otherwise falls back cleanly to full reconstruction so
    retractions and partial-interval corrections remain bit-for-bit exact.

    Reports [Limited { reason; min_retained_lsn }] whenever
    [known_at < retention.min_retained_lsn] or any frame at [<= known_at] is
    [Frame.Omitted _] or listed in [retention.omitted_lsns]. *)

val export_ndjson : Reconstruct.snapshot -> string
(** Export reconstructed relational rows as DuckDB/Arrow-friendly
    newline-delimited JSON (one JSON object per row, terminated by ['\n']). *)
