(** Contiguous LSN-indexed packed binary vector cache with optional coarse
    binary centroid IVF ([Vector_ivf]) for sub-10ms search at 500K-5M vectors. *)

type t

val build :
  ?ivf_nlist:int ->
  pad_dims:int ->
  entry_count:int ->
  iter:((int -> (string * string * string * int64 * (string * Vector_codec.encoded_vec) list) list -> unit) -> unit) ->
  unit ->
  t option

val scan :
  t ->
  ?ivf_nprobe:int ->
  indexed_up_to_lsn:int64 ->
  q_bin32:int array ->
  ?vector_field:string ->
  worst_h:int ref ->
  tail_count:int ref ->
  scored_count:int ref ->
  on_hit:(int -> Reconstruct.rel_row -> string -> Vector_codec.encoded_vec -> unit) ->
  on_slow:(Reconstruct.rel_row -> unit) ->
  Reconstruct.rel_row list ->
  unit
