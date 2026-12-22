(** KuzuDB temporal graph exporter: projects any Recollect bitemporal snapshot
    at [(known_at, valid_at)] into per-type node CSVs, per-edge-kind/pair
    relationship CSVs (annotated with provenance status), ref-observation CSVs,
    snapshot metadata, and an executable Kuzu Cypher [load.cypher] script. *)

open Recollect

type export_summary = {
  out_dir : string;
  lineage : string;
  stream : string;
  known_at : int64;
  valid_at : int64;
  canonical_hash : string;
  node_tables : string list;
  rel_tables : string list;
  node_count : int;
  edge_count : int;
  observation_count : int;
  cypher_path : string;
  manifest_path : string;
}

val sanitize_ident : string -> string
(** Normalize an entity type or edge kind into a safe Kuzu Cypher identifier. *)

val csv_field : string -> string
(** RFC 4180 CSV field quoting. *)

val export_snapshot :
  out_dir:string -> Reconstruct.snapshot -> (export_summary, string) result
(** Export [snapshot] into [out_dir] as node/relationship/observation CSVs,
    [load.cypher], and [manifest.json]. *)
