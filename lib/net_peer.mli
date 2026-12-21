(** Real durable TCP storage peer and wire client (UFS-DURABLE-1 / UFS-COMMIT-1).

    Wraps {!Disk_store} with an atomically persisted fencing and sealing record
    ([<dir>/fence.rcl], written via tmp file + [Unix.fsync] + [Unix.rename] +
    directory [fsync]). Exposes a CRC32C-checked length-prefixed binary TCP
    protocol ([RCLP\x01]) for [Ping], [Append], [Read], [GetKey], [Fence],
    [Seal], and [FetchCommitted], plus a quorum-capable TCP client. *)

type fence_state = {
  fenced_epoch : int64;
  current_epoch : int64;
  lac : int64;
  sealed_up_to_lsn : int64;
  sealed_digest : string option;
}

type peer_addr = {
  peer_id : string;
  host : string;
  port : int;
}

type peer_error =
  | Fenced of { fenced_epoch : int64; got_epoch : int64; reason : string }
  | Rejected of string
  | Unresolved of string
  | Transport_error of string

type pong = {
  peer_id : string;
  lineage : string;
  epoch : int64;
  committed_lsn : int64;
  durable_lsn : int64;
  fenced_epoch : int64;
  sealed_up_to_lsn : int64;
  sealed_digest : string option;
}

type append_ack = {
  lsn : int64;
  rev : int64;
  epoch : int64;
  deduplicated : bool;
}

type fence_ack = {
  fenced_epoch : int64;
  highest_lsn : int64;
}

type seal_ack = {
  epoch : int64;
  sealed_up_to_lsn : int64;
  digest_hex : string;
}

type fetch_result = {
  up_to_lsn : int64;
  digest_hex : string;
  frames : Frame.t list;
}

type quorum_result = {
  lsn : int64;
  epoch : int64;
  acks : (string * append_ack) list;
  failures : (string * peer_error) list;
}

val string_of_peer_error : peer_error -> string

val compute_prefix_digest : Frame.t list -> string
(** Deterministic BLAKE2B-256 digest of a committed frame prefix, chaining
    all logical frame fields and order independently of per-directory random
    [Disk_store] lineage identifiers. *)

val load_fence_state : dir:string -> (fence_state option, string) result
(** Read and verify [<dir>/fence.rcl]. Returns [Ok None] if the file does not
    exist yet, [Ok (Some state)] if valid, or [Error _] on corruption or I/O
    failure. *)

val save_fence_state : dir:string -> fence_state -> (unit, string) result
(** Atomically persist [<dir>/fence.rcl] via tmp file + [Unix.fsync] +
    [Unix.rename] + parent directory [fsync]. *)

val serve :
  peer_id:string ->
  dir:string ->
  port:int ->
  ?host:string ->
  ?stream:string ->
  ?max_bytes:int ->
  ?stop:bool ref ->
  ?on_ready:(int -> unit) ->
  unit ->
  (unit, string) result
(** Open {!Disk_store} and [<dir>/fence.rcl] under [dir], bind a TCP socket on
    [(host, port)] (default [host = "127.0.0.1"]), invoke [on_ready bound_port],
    and serve binary RPC requests until [!stop] becomes [true]. Closes the store
    and socket cleanly before returning. *)

module Client : sig
  val ping :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    unit ->
    (pong, peer_error) result

  val append :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    epoch:int64 ->
    lac:int64 ->
    Frame.t ->
    (append_ack, peer_error) result

  val read :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    from_lsn:int64 ->
    limit:int ->
    unit ->
    (int64 * Frame.t list, peer_error) result

  val get_key :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    entity_type:string ->
    key:string ->
    unit ->
    (Frame.t option, peer_error) result

  val fence :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    epoch:int64 ->
    unit ->
    (fence_ack, peer_error) result

  val seal :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    epoch:int64 ->
    committed_lsn:int64 ->
    unit ->
    (seal_ack, peer_error) result

  val fetch_committed :
    ?timeout_s:float ->
    host:string ->
    port:int ->
    up_to_lsn:int64 ->
    unit ->
    (fetch_result, peer_error) result

  val quorum_append :
    ?timeout_s:float ->
    peers:peer_addr list ->
    qa:int ->
    epoch:int64 ->
    lac:int64 ->
    Frame.t ->
    (quorum_result, peer_error * (string * peer_error) list) result
  (** Send [Append (epoch, lac, frame)] to every peer in [peers] and require at
      least [qa] distinct acknowledgements matching the requested positive LSN,
      epoch and revision. Duplicate peer IDs/endpoints are rejected before I/O.
      Any observed [Fenced] response overrides even an apparent quorum.
      If fewer than [qa] peers acknowledge, returns
      [Fenced] if any peer reported a fence, [Rejected] if all failures are
      definitive rejections with zero acks, or [Unresolved] on quorum shortfall
      or transport timeouts (UFS-COMMIT-1). *)
end
