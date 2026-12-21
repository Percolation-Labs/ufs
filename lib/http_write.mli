(** Write endpoint handlers: append, append-batch and verify, via a backend. *)

val handle_append :
  Http_types.backend -> Disk_store.t -> Http_types.request ->
  Http_types.response
(** A committed response echoes the accepted request_id. *)

val handle_append_batch :
  Http_types.backend -> Disk_store.t -> Http_types.request ->
  Http_types.response

val handle_verify : Http_types.backend -> Http_types.response
