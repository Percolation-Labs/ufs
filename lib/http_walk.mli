(** HTTP handlers for iterated agent graph walking:
    - [GET /v1/catalog]: self-describing entity types, scalar fields, and edge triples
    - [GET /v1/index]: live secondary index + bitemporal field and keyword [q=] probe
    - [GET /v1/graph]: bidirectional, edge-kind-filtered node expansion with routing summaries *)

val handle_catalog :
  ?cache:Snapshot_cache.t -> Secondary_index_live.t -> ?vectors:Vector_index.t ->
  Disk_store.t -> Http_types.request -> Http_types.response

val handle_index :
  ?cache:Snapshot_cache.t -> Secondary_index_live.t -> Disk_store.t ->
  Http_types.request -> Http_types.response

val handle_graph :
  ?cache:Snapshot_cache.t -> Disk_store.t -> Http_types.request -> Http_types.response
