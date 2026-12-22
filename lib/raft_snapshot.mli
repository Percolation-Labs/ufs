(** Streaming segment-aware snapshot export and installation (UFS-RAFT-4).

    Exports immutable committed segment manifests by BLAKE2B-256 content
    digest, streams missing segments in bounded chunks, skips segments already
    present locally with matching extent and digest, validates every segment
    and frame CRC chain in a staging directory, and swaps atomically before
    reopening {!Disk_store}. *)

type segment_spec = {
  id : int;
  bytes : int;
  digest_hex : string;
}

type manifest = {
  lineage : string;
  stream : string;
  committed_lsn : int64;
  raft_index : int64;
  raft_term : int64;
  conf_state : Raft_core.conf_state;
  segments : segment_spec list;
  manifest_digest : string;
}

val encode_manifest : manifest -> string
val decode_manifest : string -> (manifest, string) result

val export_manifest :
  dir:string ->
  Disk_store.t ->
  raft_index:int64 ->
  raft_term:int64 ->
  conf_state:Raft_core.conf_state ->
  (manifest * Raft_core.snapshot_meta, string) result

val read_segment_chunk :
  dir:string -> segment:int -> offset:int -> length:int -> (string, string) result

val install_from_chunks :
  dir:string ->
  ?max_bytes:int ->
  ?max_segment_bytes:int ->
  store:Disk_store.t ->
  manifest:manifest ->
  chunk_size:int ->
  fetch_chunk:(segment:int -> offset:int -> length:int -> (string, string) result) ->
  unit ->
  (Disk_store.t * int, string) result
(** Returns [(reopened_store, fetched_segment_count)]. Sealed segments already
    matching in [dir] are reused without fetching chunks. *)
