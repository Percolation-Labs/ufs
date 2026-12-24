(** Stateless typed decision-model judge for bounded semantic joins and
    iterated semantic graph expansion.

    Every judgement receives ONLY the criterion, the bound snapshot rows (as
    believed at [(known_at, valid_at)]), and the allowed options—never outside
    memory—preserving monotonicity of the iterated join fixpoint. *)

type verdict = {
  matched : bool;
  label : string;
  probability : float;
  model : string;
}

type config =
  | Lexical of { min_probability : float }
  | Http of {
      url : string;
      model : string;
      min_probability : float;
      timeout_s : float;
      auth_header : string option;
    }
  | Custom of (criterion:string -> rows:Reconstruct.rel_row list -> (verdict, string) result)

val lexical_similarity : criterion:string -> Reconstruct.rel_row -> Reconstruct.rel_row -> float
(** Symmetric token-overlap similarity in [[0.0, 1.0]] between two rows under
    [criterion], used as a monotone candidate threshold when no vector space is
    supplied or by the built-in deterministic [Lexical] judge. *)

val judge :
  config ->
  criterion:string ->
  known_at:int64 ->
  valid_at:int64 ->
  rows:Reconstruct.rel_row list ->
  (verdict, string) result
(** Invoke the configured decision model on [rows] under [criterion] as of
    [(known_at, valid_at)]. Returns a typed [verdict] with calibrated
    probability in [[0.0, 1.0]]. *)
