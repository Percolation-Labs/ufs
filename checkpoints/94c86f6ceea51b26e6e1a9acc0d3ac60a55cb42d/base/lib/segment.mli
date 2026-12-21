(* Append-only logical segment with private mutable state, committed-tail sealing,
   conservative bitemporal bounds, and BLAKE2B-256 digest verification. *)

type error =
  | Fenced of { segment_id : int64; segment_epoch : int64 }
  | Already_sealed of int64
  | Stale_epoch of { expected : int64; got : int64 }
  | Non_monotonic_lsn of { last_lsn : int64; got : int64 }
  | Corrupt_crc of int64
  | Digest_mismatch of { expected : string; actual : string }
  | Not_sealed of int64
  | Stream_mismatch of { expected : string; got : string }

type trailer = {
  first_lsn : int64;
  last_lsn : int64;
  min_valid_ms : int64;
  max_valid_to_ms : int64 option;
  has_open_ended : bool;
  record_count : int;
  digest_hex : string;
  key_latest : (string * (int64 * int64)) list;
}

type state =
  | Open
  | Fenced_state
  | Sealed of trailer

type t

val create : id:int64 -> stream:string -> epoch:int64 -> t
val id : t -> int64
val stream : t -> string
val epoch : t -> int64
val state : t -> state
val is_sealed : t -> bool
val trailer_opt : t -> trailer option
val last_lsn : t -> int64
val last_crc : t -> int32
val frames : t -> Frame.t list
val committed_frames : t -> up_to_lsn:int64 -> Frame.t list
val append : t -> Frame.t -> (int64, error) result
val fence : t -> epoch:int64 -> (int64, error) result
val seal_up_to : t -> epoch:int64 -> committed_lsn:int64 -> (trailer, error) result
val verify_chain : t -> bool
val clone_sealed : t -> (t, error) result
val snapshot_committed : t -> up_to_lsn:int64 -> t
val may_overlap_bitemporal : known_at:int64 -> valid_at:int64 -> t -> bool
val string_of_error : error -> string
