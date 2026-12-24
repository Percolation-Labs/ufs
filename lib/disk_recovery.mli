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
  last_lsn : int64;
  last_crc : int32;
  end_offset : int;
  truncated_bytes : int;
  min_valid : int64 option;
  max_valid : int64 option;
  has_retractions : bool;
  has_dependencies : bool;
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

val scan_files : string -> Disk_meta.t -> recovered list
(** Validate all listed extents without mutation; failure raises Failure or
    Unix_error. *)
