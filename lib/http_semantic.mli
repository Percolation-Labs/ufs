(** HTTP handlers for bounded semantic joins and iterated semantic expansion:
    - [POST /v1/semantic/join]: bounded set projection [L ⋈_c R] with mandatory
      budget and optional durable bitemporal sink.
    - [POST /v1/semantic/expand]: iterated semi-naive graph/wave expansion with
      mandatory budget, FIFO deferred resumable frontier, optional policy wave
      projection, whole-path confirmation, and optional durable sink. *)

val handle_semantic_join :
  ?cache:Snapshot_cache.t ->
  ?actor:Grant_auth.actor ->
  Http_types.backend ->
  Disk_store.t ->
  Http_types.request ->
  Http_types.response

val handle_semantic_expand :
  ?cache:Snapshot_cache.t ->
  ?actor:Grant_auth.actor ->
  Http_types.backend ->
  Disk_store.t ->
  Http_types.request ->
  Http_types.response
