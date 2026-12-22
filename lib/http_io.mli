(** Raw TCP HTTP/1.1 I/O: reads one request per connection, writes the response. *)

val send_response : Unix.file_descr -> Http_types.response -> unit
(** Write one HTTP/1.1 [Connection: close] response directly to [fd]. *)

val handle_client :
  (Http_types.request -> Http_types.response) -> Unix.file_descr -> unit
(** Serves one [Connection: close] exchange on [fd] and always closes it.
    Protocol errors and dispatcher exceptions become JSON error responses. *)
