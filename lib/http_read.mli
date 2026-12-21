(** Read endpoint handlers: health, entity, keys and history. *)

val handle_health : Disk_store.t -> Http_types.response
val handle_entity : Disk_store.t -> Http_types.request -> Http_types.response
val handle_keys : Disk_store.t -> Http_types.request -> Http_types.response
val handle_history : Disk_store.t -> Http_types.request -> Http_types.response
