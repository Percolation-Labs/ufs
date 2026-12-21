(** Bitemporal relational and reference-graph projector over one stream
    (UFS-TIME-1, UFS-EVIDENCE-1). It reports neutral observations about cited
    records; judging what they mean belongs to the consuming application. *)

type retraction_policy =
  | Reappear_earlier
  | Suppress

type rel_row = {
  stream : string;
  entity_type : string;
  key : string;
  epoch : int64;
  rev : int64;
  lsn : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  kind : Frame.kind;
  schema : string;
  author : string;
  basis : Frame.cursor list;
  payload : string;
  refs : Frame.ref_edge list;
}

type graph_edge = {
  src_stream : string;
  src_type : string;
  src_key : string;
  src_rev : int64;
  edge_kind : string;
  dst_stream : string;
  dst_type : string;
  dst_key : string;
  dst_rev : int64 option;
}

type ref_status =
  | Changed of { cited_rev : int64; current_rev : int64 }
  | Retracted of { cited_lsn : int64 }
  | Unavailable
  | Outside_coverage
      (** The target lies in another stream; this reconstruction cannot say. *)

type ref_observation = {
  source_stream : string;
  source_type : string;
  source_key : string;
  source_rev : int64;
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  status : ref_status;
}

type snapshot = {
  lineage : string;
  stream : string;
  projector_version : string;
  known_at : int64;  (** Committed LSN of [stream]; not a global clock. *)
  valid_at : int64;
  segments_scanned : int;
  segments_pruned : int;
  rows : rel_row list;
  edges : graph_edge list;
  ref_observations : ref_observation list;
  canonical_hash : string;
}

val projector_version : string
(** Projector name and format, joined with a digest of the projector sources
    taken at build time. Callers cannot override it. *)

val reconstruct_at_time :
  ?scope:string * string ->
  ?retraction_policy:retraction_policy ->
  known_at:int64 ->
  valid_at:int64 ->
  Frame.t list ->
  snapshot
(** Frames must share one lineage and stream, equal to [scope] when given;
    otherwise raises [Invalid_argument], because a scalar [known_at] cannot
    order two streams. [scope] names the stream of an empty input. *)

val row_of_frame : Frame.t -> rel_row

val assemble :
  lineage:string ->
  stream:string ->
  retraction_policy:retraction_policy ->
  known_at:int64 ->
  valid_at:int64 ->
  segments_scanned:int ->
  segments_pruned:int ->
  rel_row list ->
  ref_observation list ->
  snapshot
(** Builds a snapshot from folded rows and their observations: orders rows,
    derives edges, orders observations and computes the canonical hash. Every
    projection path, including checkpoint acceleration, finishes here so that
    equal folds hash equally. *)

val reconstruct_segments :
  ?retraction_policy:retraction_policy ->
  committed_frontier:int64 ->
  known_at:int64 ->
  valid_at:int64 ->
  Segment.t list ->
  snapshot
(** As [reconstruct_at_time], over committed frames of the given segments. *)

val find_row :
  ?stream:string ->
  entity_type:string ->
  key:string ->
  snapshot ->
  rel_row option

val reachable_subgraph :
  snapshot ->
  start_type:string ->
  start_key:string ->
  max_depth:int ->
  graph_edge list

val canonical_hash : snapshot -> string

val recompute_hash : retraction_policy:retraction_policy -> snapshot -> string
(** Recomputes the canonical hash of a snapshot, such as one decoded from
    another process, under the projector version that snapshot states. *)
