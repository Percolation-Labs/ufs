(** HTTP handlers for off-Raft vector predicates:
    - [GET /v1/vectors]: list registered [(model_id, dims)] spaces and freshness cursors
    - [POST /v1/vectors]: ingest derived embeddings for committed frame revisions
    - [POST /v1/index/search]: pre-filtered bitemporal vector / keyword / RRF hybrid search
    - [POST /v1/graph/expand]: bidirectional node expansion with optional vector hub-routing *)

val handle_vectors_list :
  Vector_index.t -> Disk_store.t -> Http_types.response

val handle_vectors_upsert :
  Vector_index.t -> default_stream:string -> Http_types.request -> Http_types.response

val handle_index_search :
  ?cache:Snapshot_cache.t -> Vector_index.t -> Disk_store.t ->
  Http_types.request -> Http_types.response

val handle_graph_expand :
  ?cache:Snapshot_cache.t -> Vector_index.t -> Disk_store.t ->
  Http_types.request -> Http_types.response
