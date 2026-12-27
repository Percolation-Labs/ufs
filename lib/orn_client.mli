(** Lazy loader and pure-OCaml HTTP client for the local Apple Silicon Metal 3
    ORN decision, embedding, and extractive span engine ([orn_ufs_daemon]).

    The model is never loaded at UFS boot. On the first semantic call
    ([ensure_ready]), UFS checks for a warm daemon at [UFS_ORN_URL] or
    [~/.cache/ufs/orn-engine.url], and if absent spawns it lazily in the
    background with idle auto-shutdown. *)

type endpoint = {
  url : string;
  model : string;
  dims : int;
  has_cavity : bool;
  cold_started : bool;
  boot_ms : float;
}

type cavity_result = {
  state : string;
  p_sufficient : float;
  p_cavity_expand : float;
  p_absent : float;
  elapsed_ms : float;
}

type span_result = {
  has_answer : bool;
  answerable_prob : float;
  span : string;
  span_conf : float;
  elapsed_ms : float;
}

val default_endpoint_file : unit -> string
val default_model_dir : unit -> string
val default_bundle_url : string

val pull_model : ?url:string -> unit -> (string, string) result
(** Download and unpack the self-contained Apple Silicon ORN daemon + calibrated
    weights into {!default_model_dir}, returning the installed daemon binary path. *)

val is_warm : ?url:string -> unit -> endpoint option
(** Probe whether a local ORN daemon is already warm without starting it. *)

val ensure_ready :
  ?url:string ->
  ?bin:string ->
  ?idle_sec:int ->
  unit ->
  (endpoint, string) result
(** Return a warm ORN endpoint, lazily launching [orn_ufs_daemon] on first use. *)

val embed_batch : endpoint -> string list -> (float array list * float, string) result
(** Embed a batch of texts into L2-normalized dense vectors for {!Vector_index}. *)

val judge_candidates :
  endpoint ->
  question:string ->
  ?known_fact:string ->
  string list ->
  ((float * float) list * float, string) result
(** Score candidate memory texts in one batched Metal call. Returns
    [(logit, probability)] aligned 1:1 with the input candidates plus elapsed ms. *)

val check_cavity :
  endpoint ->
  question:string ->
  evidence:string ->
  (cavity_result, string) result
(** Run the learned 3-class cavity / stopping policy (SUFFICIENT / CAVITY_EXPAND / ABSENT). *)

val extract_span :
  endpoint ->
  question:string ->
  passage:string ->
  (span_result, string) result
(** Run single-call Question-First causal span extraction + abstention check. *)
