(** Bounded in-memory snapshot cache with incremental delta advancement and
    automatic durable [Checkpoint] acceleration for bitemporal HTTP views. *)

type source =
  | Cache_hit
  | Delta_cache
  | Checkpoint
  | Full_fold

type entry_result = {
  snapshot : Reconstruct.snapshot;
  source : source;
  base_lsn : int64 option;
}

type walk_result = {
  walk : Walk_index.t;
  source : source;
  base_lsn : int64 option;
}

type stats = {
  hits : int;
  delta_hits : int;
  checkpoint_hits : int;
  full_folds : int;
  entries : int;
}

type t

val source_to_string : source -> string

val create : ?max_entries:int -> ?incremental_index:bool -> unit -> t
(** Create a thread-safe bounded LRU snapshot cache (default [max_entries = 16],
    [incremental_index = false]). When [incremental_index = true], [Delta_cache]
    advances reuse the parent snapshot's {!Walk_index.t} and {!Walk_text_index.t}
    via copy-on-write delta overlays instead of rebuilding from scratch. *)

val get :
  t ->
  Disk_store.t ->
  known_at:int64 ->
  valid_at:int64 ->
  retraction_policy:Reconstruct.retraction_policy ->
  entry_result
(** Obtain the exact deterministic bitemporal snapshot at [(known_at, valid_at)]
    under [retraction_policy].

    Resolution order (all producing bit-for-bit identical [canonical_hash]):
    1. Exact RAM cache hit when [known_at <= committed_lsn].
    2. Incremental RAM delta fold from the highest cached snapshot with the same
       [(lineage, stream, valid_at, retraction_policy)] and [base_lsn < known_at],
       when no delta frame retracts a pre-[base_lsn] frame (and no newer durable
       checkpoint on disk is closer to [known_at]).
    3. Durable on-disk [Checkpoint] resume + delta fold when compatible and no
       delta frame retracts a pre-checkpoint LSN.
    4. Full [Reconstruct.reconstruct_at_time] fallback. *)

val get_walk :
  t ->
  Disk_store.t ->
  known_at:int64 ->
  valid_at:int64 ->
  retraction_policy:Reconstruct.retraction_policy ->
  walk_result
(** Same as {!get}, also returning a lazily constructed and cached
    {!Walk_index.t} shared across all reads on that snapshot. *)

val stats : t -> stats
val clear : t -> unit
