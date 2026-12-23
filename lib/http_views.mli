(** View endpoint handlers: reconstruct, replay, index, graph and checkpoints. *)

val handle_reconstruct :
  ?cache:Snapshot_cache.t -> Disk_store.t -> Http_types.request -> Http_types.response
val handle_replay : Disk_store.t -> Http_types.request -> Http_types.response

val handle_index :
  ?cache:Snapshot_cache.t -> Secondary_index_live.t -> Disk_store.t ->
  Http_types.request -> Http_types.response
(** The index must belong to the given store handle. *)

val handle_graph :
  ?cache:Snapshot_cache.t -> Disk_store.t -> Http_types.request -> Http_types.response
val handle_checkpoints_list : Disk_store.t -> Http_types.response

val handle_checkpoint_save :
  Disk_store.t -> Http_types.request -> Http_types.response
