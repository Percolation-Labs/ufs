(** Lazy immutable inverted token index over a [Reconstruct.snapshot] for
    sub-millisecond bitemporal keyword search, zero-AST lazy field indexing,
    and exact per-type prefix-filtered semantic candidate retrieval. *)

type t

val create : Reconstruct.rel_row array -> t
(** Build the immutable inverted index over [rows] using a zero-AST streaming
    JSON-value tokenizer. Called lazily once per cached [Walk_index.t]. *)

val extract_field_index :
  Reconstruct.rel_row array -> field:string -> (string, int array) Hashtbl.t
(** Build a value -> sorted row-index array map for one JSON payload [field]
    in a single zero-AST streaming pass over [rows]. *)

val keyword_candidates : t -> tokens:string list -> int array option
(** Return a sorted candidate row-index array guaranteed to be a superset of
    every row matching all lowercase substring [tokens], or [None] if a linear
    scan is cheaper. *)

val semantic_candidates :
  ?entity_type:string ->
  ?allowed_ids:(int, unit) Hashtbl.t ->
  criterion:string ->
  source:Reconstruct.rel_row ->
  threshold:float ->
  limit:int ->
  t ->
  (Reconstruct.rel_row * float) list
(** Exact prefix-filtered monotone candidate retrieval (Bayardo et al.) over
    per-type semantic postings with zero false negatives. *)
