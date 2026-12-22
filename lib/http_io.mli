(** Raw TCP HTTP/1.1 I/O: reads one request per connection, writes the response. *)

val send_response : Unix.file_descr -> Http_types.response -> unit
(** Write one HTTP/1.1 [Connection: close] response directly to [fd]. *)

val drain_and_close : ?max_bytes:int -> ?timeout_s:float -> Unix.file_descr -> unit
(** Half-close the write side of [fd], drain remaining unread client bytes up to
    [max_bytes] within [timeout_s] so the peer receives the response without TCP
    RST, and close [fd]. *)

val handle_client :
  (Http_types.request -> Http_types.response) -> Unix.file_descr -> unit
(** Serves one [Connection: close] exchange on [fd] and always closes it.
    Protocol errors and dispatcher exceptions become JSON error responses. *)
