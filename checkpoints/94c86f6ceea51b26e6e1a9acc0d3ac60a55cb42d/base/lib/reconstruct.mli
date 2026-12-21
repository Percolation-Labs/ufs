(** Bitemporal relational and causal-graph projector with neutral evidence
    observations and explicit UFD policy separation (UFS-TIME-1, UFS-EVIDENCE-1). *)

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

type evidence_status =
  | Changed of { cited_rev : int64; current_rev : int64 }
  | Retracted of { cited_lsn : int64 }
  | Unavailable

type evidence_observation = {
  decision_stream : string;
  decision_type : string;
  decision_key : string;
  decision_rev : int64;
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  status : evidence_status;
}

type ufd_action =
  | Retain of string
  | Reconsider of string
  | Supersede of { reason : string }

type snapshot = {
  lineage : string;
  projector_version : string;
  known_at : int64;
  valid_at : int64;
  segments_scanned : int;
  segments_pruned : int;
  rows : rel_row list;
  edges : graph_edge list;
  evidence_observations : evidence_observation list;
  canonical_hash : string;
}

val default_projector_version : string

val reconstruct_at_time :
  ?lineage:string ->
  ?projector_version:string ->
  ?retraction_policy:retraction_policy ->
  known_at:int64 ->
  valid_at:int64 ->
  Frame.t list ->
  snapshot

val reconstruct_segments :
  ?projector_version:string ->
  ?retraction_policy:retraction_policy ->
  committed_frontier:int64 ->
  known_at:int64 ->
  valid_at:int64 ->
  Segment.t list ->
  snapshot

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

(** Separate UFD decision-evaluation tier. Consumes neutral projector
    observations and applies explicit policy rules without mutating history. *)
module Ufd_policy : sig
  type action = ufd_action =
    | Retain of string
    | Reconsider of string
    | Supersede of { reason : string }

  val evaluate :
    policy:(evidence_observation -> action) ->
    evidence_observation list ->
    (evidence_observation * action) list

  val strict_reconsider : evidence_observation -> action
  val retain_on_minor_change : evidence_observation -> action
end
