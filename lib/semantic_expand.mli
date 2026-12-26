(** Iterated semi-naive semantic graph expansion under a mandatory budget.

    Computes [Δ_{i+1} = (Δ_i ∘ L) \ P_i] across waves of stored edges and/or
    threshold-filtered semantic candidates, optionally projecting a set of
    [policies] onto each wave, confirming multi-hop judged paths ([> 2] hops)
    as a whole, and deferring overflow frontier items FIFO without dropping
    work. *)

type expand_request = {
  seed : Semantic_join.set_spec;
  deferred_in : Semantic_join.entity_ref list;
  visited_in : Semantic_join.entity_ref list;
  policies : Semantic_join.set_spec option;
  target_type : string option;
  criterion : string;
  use_stored_edges : bool;
  direction : Graph_walk.direction;
  edge_kinds : string list;
  candidate_threshold : float option;
  confirm_long_paths : bool;
  budget : Semantic_join.budget;
  judge : Semantic_judge.config;
  known_at : int64;
  valid_at : int64;
  include_payload : bool;
}

val run_expand :
  ?vectors:Vector_index.t ->
  ?query_vector:float array ->
  ?vector_model_id:string ->
  Walk_index.t ->
  expand_request ->
  (Semantic_join.run_result, string) result
