(** Pure OCaml 5.5 HTTP/1.1 + JSON server for a live queryable Recollect store. *)

type request = Http_types.request = {
  meth : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = Http_types.response = {
  status : int;
  reason : string;
  content_type : string;
  body : string;
}

type backend = Http_types.backend = {
  append : Disk_store.append_input -> Disk_store.append_outcome;
  append_batch : ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list;
  verify : unit -> (int * int64 * string, string) result;
  read_barrier : unit -> (unit, string) result;
  require_request_id : bool;
  with_store : 'a. (Disk_store.t -> 'a) -> 'a;
  raft_admin : request -> response option;
}
(** All effects must belong to the same authority as the supplied read journal.
    Omitting the backend uses the local store directly. *)

val handle_request :
  ?backend:backend -> ?index:Secondary_index_live.t -> ?vectors:Vector_index.t ->
  ?cache:Snapshot_cache.t -> ?auth:Grant_auth.config -> ?surface:Grant_auth.surface ->
  Disk_store.t -> request -> response
(** Pure in-process HTTP request dispatcher for [GET /], [GET /health],
    [POST /v1/append], [POST /v1/append-batch], [GET /v1/entity],
    [GET /v1/history], [GET /v1/reconstruct], [GET /v1/replay], and
    [GET /v1/verify]. A supplied index must belong to this store handle.
    A committed append response echoes the accepted request_id, including a
    deduplicated retry, so clients can bind the receipt to their request. *)

val serve :
  ?host:string ->
  ?stop:bool ref ->
  ?on_ready:(int -> unit) ->
  ?backend:backend ->
  ?auth:Grant_auth.config ->
  ?surface:Grant_auth.surface ->
  ?max_connections:int ->
  ?incremental_index:bool ->
  ?ivf_nlist:int ->
  ?ivf_nprobe:int ->
  port:int ->
  Disk_store.t ->
  unit
(** Bind a TCP listener on [host:port] (default [127.0.0.1]) with [SO_REUSEADDR]
    and serve HTTP/1.1 requests with [Connection: close] until [!stop] becomes
    [true]. Invokes [on_ready bound_port] immediately after [Unix.listen]. *)
