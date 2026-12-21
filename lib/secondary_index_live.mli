type t
(** UFS-INDEX-LIVE-1: retained secondary projection for one serialized store
    handle. Uses committed replay rather than rebuilding per query. Destroy this
    cache when closing its store; do not mutate its returned index. *)

val create : ?fields:string list -> Disk_store.t -> t
(** Empty cache; first refresh consumes the existing committed prefix. *)

val refresh : t -> int
(** Apply committed frames after the cached cursor, returning their count. No
    replay when unchanged. Otherwise O(log N + delta) per replay chunk, plus
    existing per-frame indexing work; bounded chunks of 1024 frames. Raises
    Failure if replay cannot supply the sampled contiguous frontier. *)

val index : t -> Secondary_index.t
(** Refresh and return the retained index for queries/stats. *)

val cursor : t -> int64
