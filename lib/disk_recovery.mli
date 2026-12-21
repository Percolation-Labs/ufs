type recovered = {
  frames : Frame.t list;
  end_offset : int;
  last_lsn : int64;
  last_crc : int32;
  truncated_bytes : int;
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
(** Read-only scan with a preceding segment cursor; never truncates. *)

val scan_files : string -> Disk_meta.t -> recovered list
(** Validate all listed extents without mutation; failure raises Failure or
    Unix_error. *)
