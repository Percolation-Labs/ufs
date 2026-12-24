(** Automated full-store backup (sealed segments + active tail + checkpoint)
    and point-in-time restore verification drills (Track 3). *)

type probe = {
  known_at : int64;
  valid_at : int64;
  expected_hash : string;
  policy : Reconstruct.retraction_policy;
}

type backup_manifest = {
  version : int;
  lineage : string;
  stream : string;
  committed_lsn : int64;
  record_count : int;
  blake2b_256 : string;
  sealed_segments : int list;
  active_ndjson : string option;
  checkpoint_file : string option;
  created_at_ms : int64;
}

type drill_report = {
  ok : bool;
  lineage : string;
  stream : string;
  rpo_lsn : int64;
  (** Verified recovered LSN ([restored_lsn = manifest.committed_lsn], RPO=0). *)
  restored_records : int;
  blake2b_256 : string;
  omitted_preserved : int;
  probes_verified : int;
  duration_ms : float;
}

val backup_store :
  Disk_store.t ->
  backup_dir:string ->
  ?include_checkpoint:bool ->
  unit ->
  (backup_manifest, string) result
(** Verify the live store on disk, export all sealed segments via
    {!Cold_exporter.export} ([Ndjson]), export any active-segment tail frames
    into [active-tail.ndjson] + [.manifest] for RPO = 0, optionally save a
    durable {!Checkpoint} under [backup_dir/checkpoint/], and atomically write
    a BLAKE2B-256-verified [backup.manifest]. *)

val read_manifest : backup_dir:string -> (backup_manifest, string) result
(** Parse and verify [backup.manifest] and its embedded BLAKE2B-256 digest. *)

val restore_and_verify :
  backup_dir:string ->
  restore_dir:string ->
  ?probes:probe list ->
  unit ->
  (drill_report, string) result
(** Verify [backup.manifest] and every exported [.ndjson] + [.manifest] digest,
    decode and CRC-verify all frames (preserving [Frame.Omitted] without
    resurrecting payloads), replay them in exact LSN order into a clean
    {!Disk_store} at [restore_dir], run {!Disk_store.verify_disk} to confirm
    exact [committed_lsn], [record_count], and [blake2b_256], and verify every
    point-in-time [(known_at, valid_at)] probe via {!Reconstruct}. *)

val report_to_json : drill_report -> Http_json.json
(** Serialize a {!drill_report} to OTel/CLI-friendly JSON. *)
