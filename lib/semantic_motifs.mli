(** Structural graph-motif primitives and hybrid candidate selection for {!Semantic_ask}.

    Distinguishes defeasible / epistemic / dependency obligation edges
    ([unless], [overrides], [refutes], [contradicts], [verifies], [requires],
    [blocked_by], [supersedes]) from ordinary associative edges, annotates
    graph-reached candidates with their edge relation for cross-attention
    scoring, and fuses BM25 + RaBitQ vector candidates via RRF. *)

val is_obligation_edge : string -> bool
val is_motif_via : string -> bool
val key_in_question : question:string -> string -> bool
val human_edge : string -> string
val row_plain_text : Reconstruct.rel_row -> string
val clean_span : string -> string
val softmax_list : float list -> float list

val merge_unique :
  limit:int ->
  (Reconstruct.rel_row * string) list ->
  (Reconstruct.rel_row * string) list ->
  (Reconstruct.rel_row * string) list

val stored_neighbors :
  ?question:string ->
  widx:Walk_index.t ->
  limit:int ->
  Reconstruct.rel_row ->
  (Reconstruct.rel_row * string * string option) list

val edge_prompt_text :
  anchor_key:string ->
  ?edge_kind:string ->
  Reconstruct.rel_row ->
  string ->
  string

val format_chain_evidence :
  root:Reconstruct.rel_row ->
  (string * string option * Reconstruct.rel_row * string) list ->
  string

val format_merged_evidence :
  prior_wits:Reconstruct.rel_row list ->
  root:Reconstruct.rel_row ->
  (string * string option * Reconstruct.rel_row * string) list ->
  string

val cal_with_cavity : dispute:bool -> float -> Orn_client.cavity_result option -> float

val dedup_rows : Reconstruct.rel_row list -> Reconstruct.rel_row list

val resolve_answer :
  ep:Orn_client.endpoint ->
  keys_only:bool ->
  question:string ->
  r0:Reconstruct.rel_row ->
  p0:float ->
  p1_win:float ->
  cert_walk:float ->
  hop1_trace:'a ->
  hops_all:'a list ->
  best_rows:Reconstruct.rel_row list ->
  (string * float * float * Reconstruct.rel_row list * 'a list * float, string) result

val hybrid_candidates :
  ?exclude:(string * string) ->
  ?vec_reserve:int ->
  k:int ->
  bm25_hits:(Reconstruct.rel_row * float) list ->
  rows:Reconstruct.rel_row list ->
  vecs_opt:Vector_index.t option ->
  qvec_opt:float array option ->
  vmodel_opt:string option ->
  unit ->
  (Reconstruct.rel_row * string) list
