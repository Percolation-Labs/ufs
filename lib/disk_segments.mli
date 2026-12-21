type t

val open_files :
  dir:string ->
  max_segment_bytes:int ->
  existing:bool ->
  Disk_meta.t ->
  t * Disk_recovery.recovered

val append : t -> bytes -> Frame.t list -> unit
val bytes : t -> int
val active_path : t -> string
val sealed : t -> Disk_segment_index.t list
val frames : t -> segment:int -> (Frame.t list, string) result
val verify : t -> (Frame.t list, string) result

val candidates : t -> valid_at:int64 -> Frame.t list
(** Metadata publication commits all extents together. Failures propagate and
    caller fences; no mutable committed state advances on failed publication.
    Sealed indexes are derived and validated against frames before using bounds.
*)

val header_bytes : t -> int list -> int
(** Header overhead for planned entry lengths, before any write/capacity check.
*)

val max_segment_bytes : t -> int
