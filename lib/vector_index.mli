(** Derived off-Raft vector predicate index for Recollect.

    Designed as a subtle entry and hub-routing predicate—not a mutable HNSW
    vector database or RAG engine:
    - Strict [(model_id, dims)] namespace isolation (mismatches are refused).
    - Deterministic Walsh-Hadamard + 1-bit RaBitQ-style binary quantization
      for fast pre-filtered [XOR + POPCNT] candidate selection, paired with
      compact symmetric int8 asymmetric rescoring on the top shortlist.
    - Keyed by [(stream, entity_type, key, rev, lsn, field)] so queries
      pre-filtered by a bitemporal {!Reconstruct.snapshot} never leak future,
      expired, superseded, or retracted records.
    - Persisted in a crash-safe CRC32C-checked derived sidecar ([vectors.rcl])
      outside the Raft WAL, tracking [indexed_up_to_lsn] per model space. *)

type t

type entry_input = {
  stream : string;
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  field : string;
  vector : float array;
}

type space_stats = {
  model_id : string;
  dims : int;
  entry_count : int;
  indexed_up_to_lsn : int64;
  binary_bytes_per_vec : int;
}

type scored_row = {
  row : Reconstruct.rel_row;
  score : float;
  hamming : int;
  matched_field : string;
}

type search_result = {
  model_id : string;
  dims : int;
  indexed_up_to_lsn : int64;
  unindexed_tail_count : int;
  candidates_scored : int;
  hits : scored_row list;
}

val create : ?path:string -> ?ivf_nlist:int -> ?ivf_nprobe:int -> unit -> t
(** Create an in-memory index, or open and replay an existing CRC-checked
    derived sidecar file at [path] (ignoring torn tail lines). Optional
    [ivf_nlist] and [ivf_nprobe] enable coarse binary IVF partitioning for
    large candidate scans ([>= 16_384] rows); omit for exact linear scans. *)

val upsert_batch :
  t ->
  model_id:string ->
  dims:int ->
  ?indexed_up_to_lsn:int64 ->
  entry_input list ->
  (space_stats, string) result
(** Quantize and index a batch of vectors into [(model_id, dims)]. Rejects
    dimension mismatches, empty model IDs, or non-finite/zero-norm vectors. *)

val spaces : t -> space_stats list
(** List all registered [(model_id, dims)] spaces sorted by [model_id]. *)

val save_mmap : t -> (string, string) result
(** Persist an immutable read-only [Bigarray] ([.vmap]) snapshot beside [path]
    for instant ~1 ms off-heap reload on subsequent restarts. *)

val search_rows :
  t ->
  model_id:string ->
  query_vector:float array ->
  ?vector_field:string ->
  ?k:int ->
  Reconstruct.rel_row list ->
  (search_result, string) result
(** Score ONLY the provided pre-filtered live snapshot rows using Stage-1
    binary [XOR + POPCNT] shortlisting and Stage-2 symmetric int8 rescoring.
    Refuses unknown [model_id] or mismatched query dimensions. *)

val rank_nodes :
  t ->
  model_id:string ->
  query_vector:float array ->
  ?vector_field:string ->
  Reconstruct.snapshot ->
  Graph_walk.node_summary list ->
  ((Graph_walk.node_summary * float option * string option) list, string) result
(** Rank a neighborhood's nodes by vector similarity to [query_vector] while
    keeping unindexed neighbors at the tail (supporting hub-routing cues). *)
