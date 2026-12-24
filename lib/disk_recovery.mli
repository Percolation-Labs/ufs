type recovered = {
  frames : Frame.t list;
  end_offset : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
}

type stream_summary = {
  record_count : int;
  first_lsn : int64;
  first_prev_crc : int32;
  last_lsn : int64;
  last_crc : int32;
  end_offset : int;
  truncated_bytes : int;
  min_valid : int64 option;
  max_valid : int64 option;
  has_retractions : bool;
  has_dependencies : bool;
  has_bounded_validity : bool;
  digest : string;
}

val recover : fd:Unix.file_descr -> Disk_meta.t -> (recovered, string) result
(** Validate before truncating; no committed corruption may alter original
    bytes. *)

val scan :
  fd:Unix.file_descr ->
  start_lsn:int64 ->
  start_crc:int32 ->
  Disk_meta.t ->
  (recovered, string) result
(** Read-only buffered scan with a preceding segment cursor; never truncates. *)

val scan_stream :
  fd:Unix.file_descr ->
  start_lsn:int64 ->
  start_crc:int32 ->
  on_frame:(Frame.t -> unit) ->
  Disk_meta.t ->
  (stream_summary, string) result
(** Streaming read-only buffered scan that invokes [on_frame] without retaining
    a [Frame.t list] in memory, returning exact segment index metadata. *)

val scan_stream_offsets :
  ?allow_any_start:bool ->
  ?compute_digest:bool ->
  ?on_digest:(string -> unit) ->
  fd:Unix.file_descr ->
  start_lsn:int64 ->
  start_crc:int32 ->
  on_frame:(offset:int -> len:int -> Frame.t -> unit) ->
  Disk_meta.t ->
  (stream_summary, string) result
(** Like {!scan_stream}, additionally passing each entry's byte [offset] and
    framed byte [len] for sparse fencepost / hint construction. *)

val scan_from_offset :
  fd:Unix.file_descr ->
  offset:int ->
  boundary:int ->
  on_frame:(Frame.t -> unit) ->
  unit
(** Buffered seek+scan starting at a verified fencepost [offset] up to
    [boundary]; validates each entry's CRC32C and supports early [Exit]. *)

val scan_files : string -> Disk_meta.t -> recovered list
(** Validate all listed extents without mutation; failure raises Failure or
    Unix_error. *)

type verify_segment_result = {
  v_count : int;
  v_first_lsn : int64;
  v_first_prev_crc : int32;
  v_last_lsn : int64;
  v_last_crc : int32;
  v_digests_buf : Buffer.t;
}

val verify_segment_fast :
  fd:Unix.file_descr -> Disk_meta.t -> (verify_segment_result, string) result
(** Zero-allocation segment verifier using {!Frame.verify_raw} and direct
    subbytes BLAKE2B-256 into a flat hex buffer (zero per-frame GC objects). *)
