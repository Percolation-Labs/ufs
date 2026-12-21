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
