(** JSON serialization and deserialization for {!Semantic_ask} results. *)

type candidate_trace = {
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  via : string;
  score : float;
  prob : float;
  preview : string;
}

type hop_trace = {
  hop : int;
  from_key : string option;
  elapsed_ms : float;
  candidates : candidate_trace list;
  selected_key : string;
  selected_prob : float;
}

type witness = {
  entity_type : string;
  key : string;
  rev : int64;
  lsn : int64;
  text : string;
}

type ask_result = {
  question : string;
  status : string;
  answer : string;
  answerable_prob : float;
  span_conf : float;
  certainty : float;
  backtracked : bool;
  model : string;
  cold_started : bool;
  model_boot_ms : float;
  vectors_synced : int;
  vector_sync_ms : float;
  known_at : int64;
  valid_at : int64;
  elapsed_ms : float;
  witnesses : witness list;
  top5 : (string * string) list;
  deferred_frontier : (string * string) list;
  hops : hop_trace list;
}

val to_json : ask_result -> Http_json.json
val of_json : Http_json.json -> (ask_result, string) result
