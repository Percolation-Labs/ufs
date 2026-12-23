(** Iterated agent graph-walking primitives over a bitemporal {!Reconstruct.snapshot}.

    Supports zero-projection orient -> index retrieve -> node expand walks:
    - {!catalog}: self-describing inventory of entity types, observed scalar
      payload fields, and typed edge triples at [(known_at, valid_at)].
    - {!search}: bitemporal entry probe matching exact scalar payload fields
      ([field=value]) and/or case-insensitive keyword tokens ([query]) over
      entity type, key, and payload, returning lightweight routing envelopes.
    - {!expand}: bounded bidirectional ([Out | In | Both]) subgraph expansion
      with optional [edge_kinds] filter, explicit [found] status (distinguishing
      missing seeds from zero-edge nodes), lightweight neighbor routing summaries
      with in/out degrees, and subgraph-scoped reference observations. *)

type direction = Out | In | Both

val direction_of_string : string -> (direction, string) result
val direction_to_string : direction -> string

type type_summary = {
  entity_type : string;
  count : int;
  fields : string list;
}

type edge_triple_summary = {
  src_type : string;
  edge_kind : string;
  dst_type : string;
  count : int;
}

type catalog = {
  lineage : string;
  stream : string;
  projector_version : string;
  known_at : int64;
  valid_at : int64;
  canonical_hash : string;
  node_count : int;
  edge_count : int;
  entity_types : type_summary list;
  edge_kinds : edge_triple_summary list;
}

type node_summary = {
  stream : string;
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  schema : string;
  author : string;
  out_degree : int;
  in_degree : int;
  payload_preview : string;
  payload : string option;
}

type search_result = {
  total_matches : int;
  truncated : bool;
  matches : node_summary list;
}

type expand_result = {
  found : bool;
  seed : node_summary option;
  direction : direction;
  max_depth : int;
  edge_kinds : string list;
  truncated : bool;
  nodes : node_summary list;
  edges : Reconstruct.graph_edge list;
  ref_observations : Reconstruct.ref_observation list;
}

val catalog : Reconstruct.snapshot -> catalog

val summarize_rows :
  ?include_payload:bool ->
  Reconstruct.snapshot ->
  Reconstruct.rel_row list ->
  node_summary list
(** Build lightweight routing summaries (with degrees from [snap.edges]) for
    only the specified [rows], avoiding O(|V|) work on top-k results. *)

val search :
  ?entity_type:string ->
  ?field:string ->
  ?value:string ->
  ?query:string ->
  ?limit:int ->
  ?include_payload:bool ->
  Reconstruct.snapshot ->
  search_result

val expand :
  ?direction:direction ->
  ?edge_kinds:string list ->
  ?limit:int ->
  ?include_payload:bool ->
  Reconstruct.snapshot ->
  start_type:string ->
  start_key:string ->
  max_depth:int ->
  expand_result
