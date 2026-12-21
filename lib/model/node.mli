(* Test model only: deterministic in-process replication, not a deployable
   mode. See docs/system-elements.md, "Replication model". *)
(* Recollect storage peer: Append, Read, GetKey, Fence, Seal, FetchSegment +
   committed-only Bitcask keydir + SWIM appetite. *)

type fault =
  | Healthy
  | Slow_fsync of int
  | Crashed

type error =
  | Node_down of string
  | Segment_not_found of int64
  | Segment_error of Segment.error

type appetite = {
  node_id : string;
  rack : string;
  free_pct : int;
  fsync_ms : int;
  score : float;
  fault : fault;
}

type t

val create : id:string -> rack:string -> ?free_pct:int -> ?base_fsync_ms:int -> unit -> t
val id : t -> string
val rack : t -> string
val fault : t -> fault
val free_pct : t -> int
val lac : t -> int64
val set_fault : t -> fault -> unit
val appetite : t -> appetite

(* RPC 1: Append — appends to segment without exposing uncommitted frames to committed_keydir. *)
val rpc_append :
  t ->
  seg_id:int64 ->
  stream:string ->
  epoch:int64 ->
  lac:int64 ->
  Frame.t ->
  (int64 * int, error) result

(* Advance committed frontier for a segment and promote frames <= lac into committed_keydir. *)
val advance_lac : t -> seg_id:int64 -> lac:int64 -> unit

(* RPC 2: Read — returns only committed frames for seg_id with lsn >= from_lsn. *)
val rpc_read : t -> seg_id:int64 -> from_lsn:int64 -> (Frame.t list * int64, error) result

(* RPC 3: GetKey — O(1) lookup against committed_keydir only; never returns uncommitted frames. *)
val rpc_get_key :
  ?stream:string -> entity_type:string -> key:string -> t -> (Frame.t option, error) result

(* O(k) entity history walk following committed prev_key_lsn pointers only. *)
val history_walk :
  ?stream:string ->
  entity_type:string ->
  key:string ->
  limit:int ->
  t ->
  (Frame.t list, error) result

(* RPC 4: Fence — fences seg_id at epoch (creating an empty fenced tombstone if absent). *)
val rpc_fence : ?stream:string -> seg_id:int64 -> epoch:int64 -> t -> (int64, error) result

(* RPC 5: Seal — trims any uncommitted tail past committed_lsn before sealing. *)
val rpc_seal :
  t -> seg_id:int64 -> epoch:int64 -> committed_lsn:int64 -> (Segment.trailer, error) result

(* RPC 6: FetchSegment — verified clone of an immutable sealed segment. *)
val rpc_fetch_segment : t -> seg_id:int64 -> (Segment.t, error) result

val install_repaired_segment : t -> Segment.t -> (Segment.trailer, error) result
val has_segment : t -> int64 -> bool
val segment_opt : t -> int64 -> Segment.t option
val segment_committed_lsn : t -> seg_id:int64 -> int64
val all_segments : t -> Segment.t list
val committed_segments : t -> Segment.t list
val string_of_error : error -> string
