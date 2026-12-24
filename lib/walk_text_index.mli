(** Lazy immutable inverted token index + parallel multi-domain builder +
    copy-on-write delta overlay for sub-millisecond bitemporal keyword search,
    zero-AST lazy field indexing, and exact per-type prefix-filtered semantic
    candidate retrieval. *)

type t

val create : ?domains:int -> Reconstruct.rel_row array -> t
(** Build the immutable inverted index over [rows] using a zero-AST streaming
    JSON-value tokenizer. Automatically parallelizes across up to [domains]
    (default 4) OCaml 5 domains when [Array.length rows >= 32_768]. *)

val with_overlay :
  t ->
  superseded:int list ->
  extra_rows:Reconstruct.rel_row array ->
  t
(** O(|extra_rows|) copy-on-write delta overlay over an immutable base index.
    Masks out [superseded] base row IDs and merges matches from [extra_rows]
    without rebuilding the base index. *)

val overlay_size : t -> int
(** Number of rows currently held in the delta overlay (0 for a fresh base). *)

val extract_field_index :
  Reconstruct.rel_row array -> field:string -> (string, int array) Hashtbl.t
(** Build a value -> sorted row-index array map for one JSON payload [field]
    in a single zero-AST streaming pass over [rows]. *)

val keyword_candidates : t -> tokens:string list -> (int array * Reconstruct.rel_row array) option
(** Return [(base_ids, extra_rows)] guaranteed to be a superset of every row
    matching all lowercase substring [tokens], or [None] if a linear scan is
    cheaper. *)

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
    per-type semantic postings (merging any active delta overlay) with zero
    false negatives. *)
