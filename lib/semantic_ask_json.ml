(* JSON serialization & parsing for Semantic_ask results. *)

open Http_json

type candidate_trace = {
  entity_type : string; key : string; rev : int64; lsn : int64;
  via : string; score : float; prob : float; preview : string;
}

type hop_trace = {
  hop : int; from_key : string option; elapsed_ms : float;
  candidates : candidate_trace list; selected_key : string; selected_prob : float;
}

type witness = { entity_type : string; key : string; rev : int64; lsn : int64; text : string }

type ask_result = {
  question : string; status : string; answer : string; answerable_prob : float;
  span_conf : float; certainty : float; backtracked : bool; model : string;
  cold_started : bool; model_boot_ms : float; vectors_synced : int; vector_sync_ms : float;
  known_at : int64; valid_at : int64; elapsed_ms : float;
  witnesses : witness list; top5 : (string * string) list;
  deferred_frontier : (string * string) list; hops : hop_trace list;
}

let to_json (r : ask_result) =
  let pj (t, k) = JObject [ ("entity_type", JString t); ("key", JString k) ] in
  let wj (w : witness) = JObject [ ("entity_type", JString w.entity_type); ("key", JString w.key); ("rev", JInt w.rev); ("lsn", JInt w.lsn); ("text", JString w.text) ] in
  let cj (c : candidate_trace) = JObject [ ("entity_type", JString c.entity_type); ("key", JString c.key); ("rev", JInt c.rev); ("lsn", JInt c.lsn); ("via", JString c.via); ("logit", JFloat c.score); ("prob", JFloat c.prob); ("preview", JString c.preview) ] in
  let hj (h : hop_trace) = JObject ([ ("hop", JInt (Int64.of_int h.hop)); ("elapsed_ms", JFloat h.elapsed_ms); ("selected_key", JString h.selected_key); ("selected_prob", JFloat h.selected_prob); ("candidates", JArray (List.map cj h.candidates)) ] @ match h.from_key with Some k -> [ ("from_key", JString k) ] | None -> []) in
  JObject [
    ("question", JString r.question); ("status", JString r.status); ("answer", JString r.answer); ("certainty", JFloat r.certainty); ("answerable_prob", JFloat r.answerable_prob);
    ("span_conf", JFloat r.span_conf); ("backtracked", JBool r.backtracked); ("model", JString r.model); ("cold_started", JBool r.cold_started); ("model_boot_ms", JFloat r.model_boot_ms);
    ("vectors_synced", JInt (Int64.of_int r.vectors_synced)); ("vector_sync_ms", JFloat r.vector_sync_ms); ("known_at", JInt r.known_at); ("valid_at", JInt r.valid_at); ("elapsed_ms", JFloat r.elapsed_ms);
    ("keys", JArray (List.map (fun w -> pj (w.entity_type, w.key)) r.witnesses)); ("witnesses", JArray (List.map wj r.witnesses)); ("top5", JArray (List.map pj r.top5));
    ("deferred_frontier", JArray (List.map pj r.deferred_frontier)); ("hops", JArray (List.map hj r.hops));
  ]

let of_json = function
  | JObject fs ->
      let jf k = List.assoc_opt k fs in
      (match jf "error" with Some (JString e) -> Error e | _ ->
      if Option.is_none (jf "status") then Error "missing 'status' in ask_result JSON" else
      let js k d = match jf k with Some (JString s) -> s | _ -> d and jfl k d = match jf k with Some (JFloat f) -> f | Some (JInt n) -> Int64.to_float n | _ -> d in
      let ji k d = match jf k with Some (JInt n) -> Int64.to_int n | _ -> d and ji64 k d = match jf k with Some (JInt n) -> n | _ -> d and jb k d = match jf k with Some (JBool b) -> b | _ -> d in
      let pairs k = match jf k with Some (JArray xs) -> List.filter_map (function JObject pf -> (match (List.assoc_opt "entity_type" pf, List.assoc_opt "key" pf) with Some (JString t), Some (JString k) -> Some (t, k) | _ -> None) | _ -> None) xs | _ -> [] in
      let wit = function JObject wf -> let g k = List.assoc_opt k wf in Some { entity_type = (match g "entity_type" with Some (JString s) -> s | _ -> ""); key = (match g "key" with Some (JString s) -> s | _ -> ""); rev = (match g "rev" with Some (JInt n) -> n | _ -> 0L); lsn = (match g "lsn" with Some (JInt n) -> n | _ -> 0L); text = (match g "text" with Some (JString s) -> s | _ -> "") } | _ -> None in
      let cand = function JObject cf -> let g k = List.assoc_opt k cf in Some { entity_type = (match g "entity_type" with Some (JString s) -> s | _ -> ""); key = (match g "key" with Some (JString s) -> s | _ -> ""); rev = (match g "rev" with Some (JInt n) -> n | _ -> 0L); lsn = (match g "lsn" with Some (JInt n) -> n | _ -> 0L); via = (match g "via" with Some (JString s) -> s | _ -> ""); score = (match g "logit" with Some (JFloat f) -> f | _ -> 0.0); prob = (match g "prob" with Some (JFloat f) -> f | _ -> 0.0); preview = (match g "preview" with Some (JString s) -> s | _ -> "") } | _ -> None in
      let hop = function JObject hf -> let g k = List.assoc_opt k hf in Some { hop = (match g "hop" with Some (JInt n) -> Int64.to_int n | _ -> 1); from_key = (match g "from_key" with Some (JString s) -> Some s | _ -> None); elapsed_ms = (match g "elapsed_ms" with Some (JFloat f) -> f | _ -> 0.0); selected_key = (match g "selected_key" with Some (JString s) -> s | _ -> ""); selected_prob = (match g "selected_prob" with Some (JFloat f) -> f | _ -> 0.0); candidates = (match g "candidates" with Some (JArray xs) -> List.filter_map cand xs | _ -> []) } | _ -> None in
      Ok { question = js "question" ""; status = js "status" "INCOMPLETE"; answer = js "answer" "<ABSTAIN>"; answerable_prob = jfl "answerable_prob" 0.0; span_conf = jfl "span_conf" 0.0; certainty = jfl "certainty" 0.0; backtracked = jb "backtracked" false; model = js "model" ""; cold_started = jb "cold_started" false; model_boot_ms = jfl "model_boot_ms" 0.0; vectors_synced = ji "vectors_synced" 0; vector_sync_ms = jfl "vector_sync_ms" 0.0; known_at = ji64 "known_at" 0L; valid_at = ji64 "valid_at" Int64.max_int; elapsed_ms = jfl "elapsed_ms" 0.0; witnesses = (match jf "witnesses" with Some (JArray xs) -> List.filter_map wit xs | _ -> []); top5 = pairs "top5"; deferred_frontier = pairs "deferred_frontier"; hops = (match jf "hops" with Some (JArray xs) -> List.filter_map hop xs | _ -> []) })
  | _ -> Error "expected JSON object"
