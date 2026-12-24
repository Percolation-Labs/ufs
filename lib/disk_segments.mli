type t

type open_summary = {
  recovered_records : int;
  end_offset : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
}

val open_files :
  dir:string ->
  max_segment_bytes:int ->
  ?max_hot_segments:int ->
  ?max_retry_entries:int ->
  ?on_frame:(Frame.t -> unit) ->
  ?on_bounded_validity:(unit -> unit) ->
  ?on_keydir_snap:(Disk_keydir_snap.t -> unit) ->
  existing:bool ->
  Disk_meta.t ->
  t * open_summary

val append : ?raft_cursor:int64 * int64 -> t -> bytes -> Frame.t list -> unit
val advance_raft_cursor : t -> index:int64 -> term:int64 -> unit
val raft_cursor : t -> int64 * int64
val extents : t -> int list
val bytes : t -> int
val active_path : t -> string
val sealed : t -> Disk_segment_index.t list
val frames : t -> segment:int -> (Frame.t list, string) result
val verify : t -> (int * int64 * string, string) result

val total_records : t -> int
val hot_segments : t -> int
val seg_tails : t -> (int64 * int32) array
val has_dependencies : t -> bool
val dir : t -> string
val find_lsn : t -> int64 -> Frame.t option
val replay : t -> after_lsn:int64 -> limit:int -> Frame.t list
val all_frames : t -> Frame.t list

val candidates : t -> valid_at:int64 -> Frame.t list
(** Metadata publication commits all extents together. Failures propagate and
    caller fences; no mutable committed state advances on failed publication.
    Sealed indexes are derived and validated against frames before using bounds.
*)

val header_bytes : t -> int list -> int
val max_segment_bytes : t -> int
val active_fence : t -> Disk_segment_hint.fencepost array
val close : t -> unit
