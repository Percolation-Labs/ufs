(** Parallel multi-domain segment recovery, hint-accelerated tiered reopen, and
    parallel seam-verified [verify_disk] over sealed [RCL1] segments. *)

type opened = {
  groups : Frame.t Dynarray.t option array;
  seg_tails : (int64 * int32) array;
  hints : Disk_segment_hint.fence_only option array;
  indexes : Disk_segment_index.t list;
  extents : int list;
  total_records : int;
  total_bytes : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
  dependencies : bool;
}

val open_segments :
  dir:string ->
  ?max_hot_segments:int ->
  ?max_retry_entries:int ->
  on_frame:(Frame.t -> unit) ->
  on_bounded_validity:(unit -> unit) ->
  ?on_keydir_snap:(Disk_keydir_snap.t -> unit) ->
  Disk_meta.t ->
  opened

val verify_parallel :
  dir:string ->
  Disk_meta.t ->
  int list ->
  (int * int64 * string, string) result
