(** Canonical binary encoding for deterministic Raft append/batch commands
    (UFS-RAFT-2). All fields including required non-empty [request_id] and
    frozen [commit_ts_ms] are encoded before Raft proposal so every replica
    produces identical canonical frames and CRC chains. *)

val encode_batch : Disk_store.append_input list -> (string, string) result
(** Validate that every input carries a non-empty [request_id] and valid
    provenance, then encode deterministically for a Raft [Normal] entry. *)

val decode_batch : string -> (Disk_store.append_input list, string) result
(** Decode a canonical batch command. An empty string ([""]) represents a
    leader election no-op and decodes to [Ok []]. *)
