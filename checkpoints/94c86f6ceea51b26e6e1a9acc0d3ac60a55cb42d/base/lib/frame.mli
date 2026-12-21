(* Immutable bitemporal record frame with unambiguous canonical binary framing and chained CRCs. *)

type cursor = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
}

type ref_edge = {
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  target_rev : int64 option;
}

type kind =
  | Live
  | Tombstone
  | Retract of int64 (* target_lsn *)
  | Omitted of { size : int; digest_hex : string; reason : string }

type t = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
  request_id : string;
  prev_key_lsn : int64 option;
  rev : int64;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : kind;
  refs : ref_edge list;
  payload : string;
  header_crc : int32;
  payload_crc : int32;
  prev_frame_crc : int32;
  chain_crc : int32;
}

val composite_key : stream:string -> entity_type:string -> key:string -> string

val payload_digest :
  valid_from_ms:int64 ->
  valid_to_ms:int64 option ->
  entity_type:string ->
  key:string ->
  kind:kind ->
  refs:ref_edge list ->
  payload:string ->
  string

val make :
  ?lineage:string ->
  ?stream:string ->
  epoch:int64 ->
  lsn:int64 ->
  ?request_id:string ->
  prev_key_lsn:int64 option ->
  rev:int64 ->
  commit_ts_ms:int64 ->
  valid_from_ms:int64 ->
  ?valid_to_ms:int64 ->
  entity_type:string ->
  key:string ->
  ?kind:kind ->
  ?refs:ref_edge list ->
  prev_frame_crc:int32 ->
  string ->
  t

val verify : expected_prev_crc:int32 -> t -> bool
val is_valid_at : valid_at:int64 -> t -> bool
val digest_material : t -> string
val encode_record : t -> string
val decode_record : string -> (t, string) result
