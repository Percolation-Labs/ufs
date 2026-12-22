(** Canonical binary checkpoint codec with CRC32C integrity trailer. *)

type checkpoint = {
  lineage : string;
  stream : string;
  cursor_lsn : int64;
  projector_version : string;
  valid_at : int64 option;
  retraction_policy : Reconstruct.retraction_policy;
  canonical_hash : string;
  rows : Reconstruct.rel_row list;
}

val encode : checkpoint -> string
val decode : string -> (checkpoint, string) result
