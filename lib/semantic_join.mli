(** Bounded semantic joins over a bitemporal Recollect snapshot.

    Projects a left set [L] against a right set [R] ([L ⋈_c R]) using a
    stateless typed decision model under a mandatory budget. *)

type entity_ref = {
  entity_type : string;
  key : string;
}

type set_spec = {
  entity_type : string option;
  field : string option;
  value : string option;
  query : string option;
  keys : entity_ref list;
}

type budget = {
  max_judgements : int;
  max_frontier : int;
  max_rounds : int;
  max_candidates_per_row : int;
}

type sink_spec = {
  entity_type : string;
  schema : string;
  author : string;
  left_edge_kind : string;
  right_edge_kind : string;
}

type join_request = {
  left : set_spec;
  right : set_spec;
  criterion : string;
  candidate_threshold : float option;
  budget : budget;
  judge : Semantic_judge.config;
  known_at : int64;
  valid_at : int64;
  include_payload : bool;
}

type matched_pair = {
  left : Reconstruct.rel_row;
  right : Reconstruct.rel_row;
  criterion : string;
  verdict : Semantic_judge.verdict;
  candidate_score : float;
  hop : int;
  via : string;
  path_confirmed : bool option;
}

type run_result = {
  matches : matched_pair list;
  deferred : entity_ref list;
  visited : entity_ref list;
  judgements_used : int;
  evaluator_calls : int;
  candidates_considered : int;
  rounds_completed : int;
  budget_exhausted : bool;
  fixpoint_reached : bool;
  known_at : int64;
  valid_at : int64;
  canonical_hash : string;
}

val ref_of_row : Reconstruct.rel_row -> entity_ref
val id_of_row : Reconstruct.rel_row -> string * string
val id_of_ref : entity_ref -> string * string
val take_n : int -> 'a list -> 'a list -> 'a list

val validate_budget : budget -> (budget, string) result
val select_rows : Reconstruct.snapshot -> set_spec -> Reconstruct.rel_row list
val row_table : Reconstruct.snapshot -> (string * string, Reconstruct.rel_row) Hashtbl.t

val run_join : Walk_index.t -> join_request -> (run_result, string) result

val sink_inputs :
  default_stream:string ->
  now_ms:int64 ->
  sink_spec ->
  run_result ->
  Disk_store.append_input list
