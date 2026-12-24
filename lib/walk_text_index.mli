(** Lazy immutable inverted token index over a [Reconstruct.snapshot] for
    sub-millisecond bitemporal keyword search and exact prefix-filtered
    monotone semantic candidate retrieval ([Semantic_join] & [Semantic_expand]). *)

type t

val create : Reconstruct.rel_row array -> t
(** Build the immutable inverted index over [rows] using a zero-AST streaming
    JSON-value tokenizer. Called lazily once per cached [Walk_index.t]. *)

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
(** Exact prefix-filtered monotone candidate retrieval (Bayardo et al.):
    returns up to [limit] rows (in ascending snapshot order) whose exact
    [Semantic_judge.lexical_similarity ~criterion source row >= threshold],
    skipping ultra-frequent postings via the pigeonhole prefix bound with zero
    false negatives. *)
