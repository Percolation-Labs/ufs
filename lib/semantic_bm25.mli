(** Fast stopword-filtered stemmed BM25 index over live bitemporal snapshot rows
    with query-time fuzzy 3-gram vocabulary expansion (zero index bloat) and
    weighted multi-part queries for 2-hop bridge traversal. *)

type t

val create : (Reconstruct.rel_row -> string) -> Reconstruct.rel_row array -> t
val topk : ?exclude:(string * string) -> k:int -> t -> string -> (Reconstruct.rel_row * float) list

val topk_weighted :
  ?exclude:(string * string) ->
  k:int ->
  t ->
  (string * float) list ->
  (Reconstruct.rel_row * float) list
(** Score documents using weighted query segments, e.g. [(question, 2.0); (bridge_text, 1.0)]. *)
