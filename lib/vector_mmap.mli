(** Read-only immutable [Bigarray] ([Unix.map_file]) sidecar for {!Vector_index}.

    Maps pre-packed RaBitQ binary codes, symmetric [int8] rescore vectors,
    LSN-to-slot tables, string metadata, and optional coarse binary IVF buckets
    directly off the OCaml GC heap with 64 KiB page-aligned sections (portable
    across 4 KiB x86_64 Linux, 16 KiB Apple Silicon, and 64 KiB ARM64 Linux).
    Attach time on 1,000,000 x 256d vectors is ~1 ms with ~0 MB OCaml GC heap. *)

type t

val mmap_path_of : string -> string
val model_id : t -> string
val dims : t -> int
val pad_dims : t -> int
val n_slots : t -> int
val nlist : t -> int
val source_size : t -> int64
val indexed_up_to_lsn : t -> int64

val save :
  path:string ->
  source_size:int64 ->
  model_id:string ->
  dims:int ->
  pad_dims:int ->
  indexed_up_to_lsn:int64 ->
  ?ivf_nlist:int ->
  entry_count:int ->
  iter:((int -> (string * string * string * int64 * (string * Vector_codec.encoded_vec) list) list -> unit) -> unit) ->
  unit ->
  (t, string) result

val open_ro : path:string -> (t, string) result

val scan :
  t ->
  ?ivf_nprobe:int ->
  delta_ver:int ->
  indexed_up_to_lsn:int64 ->
  q_bin32:int array ->
  ?vector_field:string ->
  is_overridden:(int -> bool) ->
  worst_h:int ref ->
  tail_count:int ref ->
  scored_count:int ref ->
  on_hit:(int -> Reconstruct.rel_row -> string -> int -> unit) ->
  on_slow:(Reconstruct.rel_row -> unit) ->
  Reconstruct.rel_row list ->
  unit
(** Stage-1 scan over off-heap [Bigarray] codes; [on_hit h row field slot] passes
    the off-heap [slot] index for Stage-2 {!dot_int8_slot} rescoring. *)

val dot_int8_slot : t -> q_unit:float array -> slot:int -> float

val rank_row :
  t ->
  q_unit:float array ->
  ?vector_field:string ->
  stream:string ->
  entity_type:string ->
  key:string ->
  rev:int64 ->
  lsn:int64 ->
  unit ->
  (float * string) option
