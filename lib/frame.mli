(* Immutable bitemporal record frame with unambiguous canonical binary framing
   and chained CRCs. Every frame carries its provenance (UFS-PROV-1): the schema
   identity that interprets its payload, the author that asserted it, and the
   read basis its writer declared. *)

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

type format =
  | Legacy_v1
      (** Written before provenance existed: [schema] and [author] are empty
          and [basis] is undeclared. Readable and verifiable, never written. *)
  | Current
      (** Carries schema identity, author and declared read basis. *)

type t = {
  format : format;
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
  schema : string;  (** Versioned schema identity; opaque to storage. *)
  author : string;  (** Principal that asserted the record, as declared. *)
  basis : cursor list;
      (** Cursors the writer had observed; [[]] means none declared. *)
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
  schema:string ->
  author:string ->
  basis:cursor list ->
  refs:ref_edge list ->
  payload:string ->
  string
(** Retry-identity digest of everything a writer supplies. Schema, author and
    basis are bound, so a retry that changes any of them conflicts. *)

val provenance_error : schema:string -> author:string -> basis:cursor list -> string option
(** [Some reason] when a new append's provenance is invalid: empty schema or
    author, or a basis cursor with empty lineage/stream or negative position. *)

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
  ?schema:string ->
  ?author:string ->
  ?basis:cursor list ->
  ?refs:ref_edge list ->
  prev_frame_crc:int32 ->
  string ->
  t
(** Always produces a [Current] frame. Provenance is validated by the storage
    adapters that accept appends, not here, so that model and re-framing code
    can construct frames directly. *)

val make_and_encode :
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
  ?schema:string ->
  ?author:string ->
  ?basis:cursor list ->
  ?refs:ref_edge list ->
  prev_frame_crc:int32 ->
  string ->
  t * string
(** Like {!make}, returning both the frame and its canonical wire encoding in a
    single serialization pass (no duplicate header encoding). *)

val verify : expected_prev_crc:int32 -> t -> bool
val is_valid_at : valid_at:int64 -> t -> bool
val digest_material : t -> string
val encode_record : t -> string
val decode_record : string -> (t, string) result
(** Decodes both [Legacy_v1] and [Current] frames. *)

val decode_and_verify :
  ?any_prev:bool -> expected_prev_crc:int32 -> string -> (t, string) result
(** Decodes a canonical record and verifies its header, payload, and chain CRCs
    directly against the input wire bytes without re-encoding the header. *)

val verify_raw :
  ?any_prev:bool ->
  expected_prev_crc:int32 ->
  expected_lineage:string ->
  expected_stream:string ->
  string ->
  off:int ->
  len:int ->
  (int64 * int64 * int32 * int32, string) result
(** Zero-allocation canonical framing and CRC verifier directly on slice
    [[off, off + len)]. Returns [(epoch, lsn, prev_frame_crc, chain_crc)]. *)
