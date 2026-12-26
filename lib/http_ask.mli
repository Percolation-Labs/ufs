(** HTTP handler for [POST /v1/ask]: bitemporal semantic traversal returning
    exact node keys, calibrated certainty, optional verbatim span, and trace. *)

val handle_ask :
  ?cache:Snapshot_cache.t ->
  Vector_index.t ->
  Disk_store.t ->
  Http_types.request ->
  Http_types.response
