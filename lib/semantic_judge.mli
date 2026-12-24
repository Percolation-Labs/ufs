(** Stateless typed decision-model judge for bounded semantic joins and
    iterated semantic graph expansion.

    Every judgement receives ONLY the criterion and the bound snapshot rows
    believed at [(known_at, valid_at)]—never external memory—preserving
    monotonicity of the iterated join fixpoint.

    Use {!judge_batch} so Jev System One ([/v1/systemone]) and HTTP evaluators
    score many candidate pairs per request over deduplicated [state.entities],
    avoiding slow and expensive 1-call-per-pair evaluation. *)

type verdict = {
  matched : bool;
  label : string;
  probability : float;
  model : string;
}

type batch_result = {
  verdicts : verdict list;
  evaluator_calls : int;
}

type config =
  | Lexical of { min_probability : float }
  | Jev of {
      url : string;
      model : string;
      min_probability : float;
      timeout_s : float;
      batch_size : int;
      auth_header : string option;
    }
  | Http of {
      url : string;
      model : string;
      min_probability : float;
      timeout_s : float;
      batch_size : int;
      auth_header : string option;
    }
  | Custom of (criterion:string -> rows:Reconstruct.rel_row list -> (verdict, string) result)

val default_jev_url : string
val default_batch_size : int

type token_set

val tokenize_text : string -> token_set
val tokenize_row : Reconstruct.rel_row -> token_set
val similarity_tokens : criterion_tokens:token_set -> token_set -> token_set -> float

val lexical_similarity : criterion:string -> Reconstruct.rel_row -> Reconstruct.rel_row -> float
(** Symmetric Jaccard similarity in [[0.0, 1.0]] over payload leaf values and
    entity keys, used as a monotone candidate threshold or by the deterministic
    [Lexical] judge. *)

val judge_batch :
  config ->
  criterion:string ->
  known_at:int64 ->
  valid_at:int64 ->
  items:Reconstruct.rel_row list list ->
  (batch_result, string) result
(** Evaluate a batch of row-tuples under [criterion] as of [(known_at, valid_at)].
    For [Jev], deduplicates entities in [state.entities] and packs up to
    [batch_size] [noul] questions into a single System One request. Returns
    verdicts aligned 1:1 with [items] plus the number of evaluator round-trips. *)

val judge :
  config ->
  criterion:string ->
  known_at:int64 ->
  valid_at:int64 ->
  rows:Reconstruct.rel_row list ->
  (verdict, string) result
(** Single-item convenience wrapper around {!judge_batch}. *)
