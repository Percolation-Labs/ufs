(** UFS Data-Tier Semantic Ask engine.

    Combines bitemporal snapshot reconstruction, UFS's native RaBitQ binary+int8
    vector sidecar, fast stemmed+fuzzy BM25, stored [refs] graph edges, and a
    lazily loaded local Apple Silicon ORN decision + span model to answer
    rich-text questions or return fast [keys_only] subgraphs with calibrated
    certainty, deferred frontiers, and an inspectable hop trace. *)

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

type session
(** Pre-indexed immutable snapshot + BM25 + optional RaBitQ vector handle for
    zero-rebuild repeated queries (used by [ufs repl] and [POST /v1/ask]). *)

val row_plain_text : Reconstruct.rel_row -> string

val create_session :
  ?cache:Snapshot_cache.t ->
  ?use_vectors:bool ->
  ?known_at:int64 ->
  ?valid_at:int64 ->
  ?entity_type:string ->
  ?vectors:Vector_index.t ->
  Disk_store.t ->
  session

val ask_session :
  ?url:string ->
  ?bin:string ->
  ?keys_only:bool ->
  ?max_hops:int ->
  ?query_vector:float array ->
  ?vector_model_id:string ->
  session ->
  question:string ->
  (ask_result, string) result

val ask :
  ?url:string ->
  ?bin:string ->
  ?use_vectors:bool ->
  ?keys_only:bool ->
  ?max_hops:int ->
  ?query_vector:float array ->
  ?vector_model_id:string ->
  ?known_at:int64 ->
  ?valid_at:int64 ->
  ?entity_type:string ->
  ?vectors:Vector_index.t ->
  Disk_store.t ->
  question:string ->
  (ask_result, string) result

val to_json : ask_result -> Http_json.json
val of_json : Http_json.json -> (ask_result, string) result
