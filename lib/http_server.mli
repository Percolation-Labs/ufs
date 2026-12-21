(** Pure OCaml 5.5 HTTP/1.1 + JSON server for a live queryable Recollect store. *)

type request = {
  meth : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = {
  status : int;
  reason : string;
  content_type : string;
  body : string;
}

val handle_request : Disk_store.t -> request -> response
(** Pure in-process HTTP request dispatcher for [GET /], [GET /health],
    [POST /v1/append], [POST /v1/append-batch], [GET /v1/entity],
    [GET /v1/history], [GET /v1/reconstruct], [GET /v1/replay], and
    [GET /v1/verify]. *)

val serve :
  ?host:string ->
  ?stop:bool ref ->
  ?on_ready:(int -> unit) ->
  port:int ->
  Disk_store.t ->
  unit
(** Bind a TCP listener on [host:port] (default [127.0.0.1]) with [SO_REUSEADDR]
    and serve HTTP/1.1 requests with [Connection: close] until [!stop] becomes
    [true]. Invokes [on_ready bound_port] immediately after [Unix.listen]. *)
