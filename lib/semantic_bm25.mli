(** Fast stopword-filtered stemmed BM25 index over live bitemporal snapshot rows
    with query-time fuzzy 3-gram vocabulary expansion, UTF-8 safe truncation,
    markdown/HTML prose cleaning, and novel-term bridge weighting for 2-hop traversal. *)

type t

val normalize_ws : string -> string
val sanitize_utf8 : string -> string
val utf8_trunc : int -> string -> string
val clean_prose : string -> string
val split_markdown_chunks : base_key:string -> max_c:int -> overlap:int -> string -> (string * string * string) list

val create : (Reconstruct.rel_row -> string) -> Reconstruct.rel_row array -> t

val create_cached : cache_path:string -> fingerprint:string -> (Reconstruct.rel_row -> string) -> Reconstruct.rel_row array -> t
(** Load a BLAKE256-verified persisted BM25 index if [cache_path] matches
    [fingerprint] and row count, otherwise build and atomically persist it. *)

val topk : ?exclude:(string * string) -> k:int -> t -> string -> (Reconstruct.rel_row * float) list

val topk_weighted :
  ?exclude:(string * string) ->
  k:int ->
  t ->
  (string * float) list ->
  (Reconstruct.rel_row * float) list

val topk_bridge :
  ?exclude:(string * string) ->
  k:int ->
  t ->
  question:string ->
  bridge_text:string ->
  (Reconstruct.rel_row * float) list
(** Hop-2 bridge retrieval: boosts newly disclosed terms from [bridge_text] not already
    present in [question] so Hop 2 follows novel entities rather than echoing Hop 1. *)
