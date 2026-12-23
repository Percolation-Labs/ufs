(** Canonical binary encoding for deterministic Raft append/batch commands
    (UFS-RAFT-2). All fields including required non-empty [request_id] and
    frozen [commit_ts_ms] are encoded before Raft proposal so every replica
    produces identical canonical frames and CRC chains. *)

val encode_batch : ?atomic:bool -> Disk_store.append_input list -> (string, string) result
(** Validate that every input carries a non-empty [request_id] and valid
    provenance, then encode deterministically (v2 format) for a Raft [Normal]
    entry, including [atomic], [expected_rev], and [expected_lsn]. *)

val decode_batch_full : string -> (bool * Disk_store.append_input list, string) result
(** Decode a canonical batch command (v1 ["RCLC\000\001"] or v2 ["RCLC\000\002"])
    returning [(atomic, inputs)]. An empty string ([""]) represents a leader
    election no-op and decodes to [Ok (false, [])]. *)

val decode_batch : string -> (Disk_store.append_input list, string) result
(** Decode a canonical batch command (v1 or v2), discarding the [atomic] flag. *)
