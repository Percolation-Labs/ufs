(** Opt-in coarse binary centroid IVF index over [Vector_flat.t] for sub-10ms
    pre-filtered search at 500K-5M+ live vectors.

    Disabled by default (sub-1M regime uses exact [Vector_flat] scans). Enabled
    via [~ivf_nlist] / [~ivf_nprobe] on [Vector_index.create] for large
    candidate sets ([>= 16_384] rows), while preserving exact bitemporal and
    grant pre-filtering via an LSN bitset. *)

type t

val build :
  nlist:int ->
  words:int ->
  packed:int array ->
  n_slots:int ->
  slot_lsn:int array ->
  t option

val probe_buckets :
  t ->
  q_bin32:int array ->
  nprobe:int ->
  int list
(** Return the top [nprobe] closest centroid bucket IDs for [q_bin32]. *)

val iter_bucket :
  t ->
  bucket:int ->
  (slot:int -> lsn:int -> packed:int array -> off:int -> unit) ->
  unit
(** Iterate every slot in centroid [bucket] with its contiguous packed offset. *)

val export_flat : t -> int * int array * int array * int array * int array
(** Returns [(nlist, centroids, bucket_offsets, flat_slots, flat_packed)] for
    read-only [Bigarray] persistence in {!Vector_mmap}. *)
