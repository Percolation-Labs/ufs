type t

val open_client :
  dir:string ->
  stream:string ->
  peers:Net_peer.peer_addr list ->
  qa:int ->
  epoch:int64 ->
  unit ->
  (t, string) result
(** Fixed-ensemble, single-coordinator authority. The coordinator directory must
    survive restart. Missing authority on a nonempty journal is refused. No
    automatic election, epoch takeover or failover. *)

val store : t -> Disk_store.t
(** Read-only journal view; callers must use [append] for all mutations. *)

val append : t -> Disk_store.append_input -> Disk_store.append_outcome
(** Nonempty request identity required. Durable pending intent precedes RPC;
    matching quorum precedes journal commit; quorum seal precedes
    acknowledgement. An unresolved intent blocks unrelated writes until
    retry/recovery resolves it. *)

val repair : t -> (unit, string) result

val verify : t -> (int * int64 * string, string) result
(** Require a quorum of peers to agree with the coordinator's committed prefix.
*)

val close : t -> unit
