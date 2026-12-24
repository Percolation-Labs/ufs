(** Precomputed immutable walk index over one [Reconstruct.snapshot].

    Built lazily once per cached snapshot in [Snapshot_cache] and reused across
    [/v1/catalog], [/v1/index], [/v1/graph], [/v1/index/search], and
    [/v1/graph/expand] so 1-hop expansions run in [O(degree)] rather than
    rebuilding adjacency and degree tables on every HTTP turn. *)

type t

val create : Reconstruct.snapshot -> t
val advance_delta :
  t -> known_at:int64 -> materialize_snap:(unit -> Reconstruct.snapshot) -> delta_frames:Frame.t list -> t option
val snapshot : t -> Reconstruct.snapshot
val find_row : t -> entity_type:string -> key:string -> Reconstruct.rel_row option
val row_index_of : t -> entity_type:string -> key:string -> int option
val rows_of_type : t -> string -> Reconstruct.rel_row list
val text_index : t -> Walk_text_index.t
val catalog : t -> Graph_walk.catalog

val summarize_rows :
  ?include_payload:bool -> t -> Reconstruct.rel_row list -> Graph_walk.node_summary list

val search :
  ?entity_type:string ->
  ?field:string ->
  ?value:string ->
  ?query:string ->
  ?limit:int ->
  ?include_payload:bool ->
  t ->
  Graph_walk.search_result

val expand :
  ?direction:Graph_walk.direction ->
  ?edge_kinds:string list ->
  ?limit:int ->
  ?include_payload:bool ->
  t ->
  start_type:string ->
  start_key:string ->
  max_depth:int ->
  Graph_walk.expand_result
