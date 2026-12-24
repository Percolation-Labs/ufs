(** Contiguous LSN-indexed packed binary vector cache for exact Stage-1
    Hamming scans without hash-bucket pointer chasing. *)

type t

val build :
  pad_dims:int ->
  entry_count:int ->
  iter:((int -> (string * string * string * int64 * (string * Vector_codec.encoded_vec) list) list -> unit) -> unit) ->
  t option

val scan :
  t ->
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
