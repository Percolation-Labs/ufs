(* Test model only: deterministic in-process replication, not a deployable
   mode. See docs/system-elements.md, "Replication model". *)
(* Embedded metadata CAS ring + E=3/Qw=3/Qa=2 quorum coordinator with 3-way commit
   outcomes, durable request_id deduplication, tainted-segment fence/roll, and
   authoritative sealed-extent repair. *)

module Meta_ring : sig
  type cas_error =
    | Conflict
    | No_quorum

  type t

  val create : Node.t list -> t
  val live_voters : t -> int
  val has_quorum : t -> bool
  val get : t -> key:string -> (string * int) option
  val cas : t -> key:string -> expect:int option -> value:string -> (int, cas_error) result
  val list : t -> prefix:string -> (string * string * int) list
end

type error =
  | Quorum_not_reached of { required : int; acked : int; errors : string list }
  | Metadata_error of Meta_ring.cas_error
  | No_healthy_source of int64
  | Repair_failed of Node.error

type commit_receipt = {
  lineage : string;
  stream : string;
  segment_id : int64;
  epoch : int64;
  lsn : int64;
  rev : int64;
  lac : int64;
  request_id : string;
  acked_nodes : string list;
  effective_latency_ms : int;
}

type append_outcome =
  | Committed of commit_receipt
  | Rejected of string
  | Unresolved of { request_id : string; lsn : int64; reason : string }

type t

val bootstrap :
  ?lineage:string ->
  ?qa:int ->
  stream:string ->
  voters:Node.t list ->
  standby:Node.t list ->
  unit ->
  t

val committed_frontier : t -> int64
val lineage : t -> string
val stream : t -> string
val current_epoch : t -> int64
val active_segment_id : t -> int64
val is_tainted : t -> bool
val nodes : t -> Node.t list
val ensemble : t -> Node.t list
val ensemble_ids : t -> string list

val quorum_append :
  t ->
  ?request_id:string ->
  commit_ts_ms:int64 ->
  valid_from_ms:int64 ->
  ?valid_to_ms:int64 ->
  entity_type:string ->
  key:string ->
  ?kind:Frame.kind ->
  ?schema:string ->
  ?author:string ->
  ?basis:Frame.cursor list ->
  ?refs:Frame.ref_edge list ->
  string ->
  append_outcome

val attempt_zombie_append :
  t ->
  seg_id:int64 ->
  stale_epoch:int64 ->
  lsn:int64 ->
  entity_type:string ->
  key:string ->
  string ->
  (int, string list) result

val fence_seal_and_roll : t -> (Segment.trailer * int64 * string list, error) result

val autonomous_repair :
  t -> target:Node.t -> seg_id:int64 -> (Segment.trailer * string, error) result

val collect_committed_segments : t -> Segment.t list
val committed_frames : t -> Frame.t list
val meta_entries : t -> prefix:string -> (string * string * int) list
val sealed_catalog : t -> (int64 * Segment.trailer * string list) list
val string_of_error : error -> string
