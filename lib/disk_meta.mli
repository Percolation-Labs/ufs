type t = {
  lineage : string;
  stream : string;
  epoch : int64;
  committed_lsn : int64;
  committed_bytes : int option;
  max_bytes : int option;
  segments : int list;
  applied_raft_index : int64;
  applied_raft_term : int64;
}

val write_meta_atomic :
  dir:string -> meta_path:string -> t -> (unit, string) result

val read_meta : string -> (t, string) result
(** Reading legacy metadata returns [committed_bytes=None]. Publication requires
    a nonnegative LSN and [Some extent] at least the segment header size;
    invalid extents return Error. Writes sync the temporary file, rename, then
    sync the directory. An Error may follow publication; callers must fence and
    reopen. *)
