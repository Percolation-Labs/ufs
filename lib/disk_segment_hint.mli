(** Per-segment immutable binary hint sidecar ([seg-NNNNNNNN.hint], HNT1) with
    sparse stride-64 LSN fenceposts and deduplicated winning-key locations.

    Strictly derived from sealed [RCL1] segments and bound by CRC32C + exact
    segment byte extent and [(start_lsn, start_crc) -> (last_lsn, last_crc)]
    chain cursors. Enables sub-second 5M-frame tiered reopens and O(log N)
    cold [find_lsn] / [history_walk] / [replay] via targeted [pread]. *)

type fencepost = {
  lsn : int64;
  offset : int;
}

type key_loc = {
  entity_type : string;
  key : string;
  lsn : int64;
  offset : int;
  len : int;
}

type frame_loc = {
  offset : int;
  len : int;
}

type t = {
  id : int;
  bytes : int;
  record_count : int;
  first_lsn : int64;
  last_lsn : int64;
  start_lsn : int64;
  start_crc : int32;
  last_crc : int32;
  has_bounded_validity : bool;
  has_retractions : bool;
  has_dependencies : bool;
  fenceposts : fencepost array;
  winners : key_loc array;
  retracts : frame_loc array;
}

type fence_only = {
  f_id : int;
  f_bytes : int;
  f_fenceposts : fencepost array;
}

type prefix = {
  p_id : int;
  p_bytes : int;
  p_record_count : int;
  p_first_lsn : int64;
  p_last_lsn : int64;
  p_start_lsn : int64;
  p_start_crc : int32;
  p_last_crc : int32;
  p_has_bounded_validity : bool;
  p_has_retractions : bool;
  p_has_dependencies : bool;
  p_fence : fence_only;
}

val stride : int
val path : dir:string -> id:int -> string

val build_from_offsets :
  id:int ->
  bytes:int ->
  start_lsn:int64 ->
  start_crc:int32 ->
  (int * int * Frame.t) list ->
  t

val write : dir:string -> t -> unit
val read : dir:string -> id:int -> (t, string) result
val read_prefix : dir:string -> id:int -> (prefix, string) result
val strip_for_ram : t -> fence_only
val fencepost_offset : fence_only -> target_lsn:int64 -> int
val pread_frame_at : fd:Unix.file_descr -> offset:int -> len:int -> (Frame.t, string) result
