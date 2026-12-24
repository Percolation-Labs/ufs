(** Clean-head derived [keydir.snap] ([KD1]) sidecar for sub-200 ms 5M-frame
    tiered reopens.

    Strictly derived and pinned to [meta.rcl]'s exact [(lineage, stream,
    committed_lsn, last_chain_crc, extents)] frontier with a full-file CRC32C
    and parallel 8-domain frame decoding. Any mismatch, truncation, or corruption
    fails closed into the [.hint] or 8-domain raw recovery ladder. *)

type retry_entry = {
  req_id : string;
  pdigest : string;
  epoch : int64;
  lsn : int64;
  rev : int64;
  commit_ts_ms : int64;
}

type t = {
  lineage : string;
  stream : string;
  snap_lsn : int64;
  snap_crc : int32;
  total_records : int;
  has_bounded_validity : bool;
  has_dependencies : bool;
  extents : int list;
  seg_tails : (int64 * int32) array;
  active_fenceposts : Disk_segment_hint.fencepost array;
  key_frames : Frame.t array;
  retract_frames : Frame.t array;
  retry_entries : retry_entry array;
}

val path : dir:string -> string
val write : dir:string -> t -> unit
val read : dir:string -> (t, string) result
val remove : dir:string -> unit

val write_from_tables :
  dir:string ->
  lineage:string ->
  stream:string ->
  snap_lsn:int64 ->
  snap_crc:int32 ->
  total_records:int ->
  has_bounded_validity:bool ->
  has_dependencies:bool ->
  extents:int list ->
  seg_tails:(int64 * int32) array ->
  active_fenceposts:Disk_segment_hint.fencepost array ->
  keydir:(string, Frame.t) Hashtbl.t ->
  retracts_by_target:(int64, Frame.t list) Hashtbl.t ->
  retry_order:string Queue.t ->
  retry_lookup:(string -> (string * int64 * int64 * int64 * int64) option) ->
  unit

val apply_to_tables :
  stream:string ->
  keydir:(string, Frame.t) Hashtbl.t ->
  retracts_by_target:(int64, Frame.t list) Hashtbl.t ->
  retry_order:string Queue.t ->
  on_retry:(retry_entry -> unit) ->
  t ->
  unit

val map_parallel : ?max_domains:int -> 'a array -> (int -> 'a -> 'b) -> 'b array
