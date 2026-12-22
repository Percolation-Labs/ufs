(** Canonical binary encoding/decoding for {!Raft_core} values.

    Shared by the private {!Raft_rs} C-ABI bridge and the framed peer TCP
    transport / Raft WAL adapters. Pure OCaml; zero FFI or Protobuf types. *)

val encode_create_req :
  Raft_core.config ->
  Raft_core.hard_state ->
  Raft_core.conf_state ->
  Raft_core.snapshot_meta option ->
  Raft_core.entry list ->
  string

val encode_message : Raft_core.message -> string
val decode_message : string -> (Raft_core.message, string) result

val encode_entry : Raft_core.entry -> string
val decode_entry : string -> (Raft_core.entry, string) result

val encode_hard_state : Raft_core.hard_state -> string
val decode_hard_state : string -> (Raft_core.hard_state, string) result

val encode_conf_state : Raft_core.conf_state -> string
val decode_conf_state : string -> (Raft_core.conf_state, string) result

val encode_conf_change : Raft_core.conf_change -> string
val decode_conf_change : string -> (Raft_core.conf_change, string) result

val encode_snapshot_meta : Raft_core.snapshot_meta -> string
val decode_snapshot_meta : string -> (Raft_core.snapshot_meta, string) result

val encode_bytes : string -> string
val encode_u64 : int64 -> string
val encode_report_snapshot : to_node:int64 -> ok:bool -> string

val encode_advance :
  Raft_core.advance_ack ->
  compact_to:int64 option ->
  snapshot:Raft_core.snapshot_meta option ->
  string

val decode_bool : string -> (bool, string) result
val decode_ready : string -> (Raft_core.ready, string) result
val decode_status : string -> (Raft_core.status, string) result
val decode_error : string -> (Raft_core.error, string) result
