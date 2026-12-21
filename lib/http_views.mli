(** View endpoint handlers: reconstruct, replay, index, graph and checkpoints. *)

val handle_reconstruct :
  Disk_store.t -> Http_types.request -> Http_types.response
val handle_replay : Disk_store.t -> Http_types.request -> Http_types.response

val handle_index :
  Secondary_index_live.t -> Disk_store.t -> Http_types.request ->
  Http_types.response
(** The index must belong to the given store handle. *)

val handle_graph : Disk_store.t -> Http_types.request -> Http_types.response
val handle_checkpoints_list : Disk_store.t -> Http_types.response

val handle_checkpoint_save :
  Disk_store.t -> Http_types.request -> Http_types.response
