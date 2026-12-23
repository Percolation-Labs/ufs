(** HTTP request/response/backend types, wire limits and request-id minting. *)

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

type backend = {
  append : Disk_store.append_input -> Disk_store.append_outcome;
  append_batch : ?atomic:bool -> Disk_store.append_input list -> Disk_store.append_outcome list;
  verify : unit -> (int * int64 * string, string) result;
  read_barrier : unit -> (unit, string) result;
  require_request_id : bool;
  with_store : 'a. (Disk_store.t -> 'a) -> 'a;
  raft_admin : request -> response option;
}

val local_backend : Disk_store.t -> backend
(** Effects applied directly to the supplied local store. *)

val max_header_bytes : int
val max_body_bytes : int

val now_ms : unit -> int64

val next_request_id : unit -> string
(** A fresh process-local request id for appends that omit one. *)
