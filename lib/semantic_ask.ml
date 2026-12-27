(* UFS Data-Tier Semantic Ask: bitemporal snapshot + RaBitQ vectors + stored
   refs + stemmed/fuzzy BM25 + lazily loaded Apple Silicon ORN engine. *)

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

type session = { widx : Walk_index.t; live_rows : Reconstruct.rel_row list; bm25 : Semantic_bm25.t; idx_ms : float; vecs_opt : Vector_index.t option; known_at : int64; valid_at : int64 }

let ( let* ) = Result.bind

let normalize_ws = Semantic_bm25.normalize_ws
let trunc = Semantic_bm25.utf8_trunc

let rec collect_json buf = function
  | JString s -> Buffer.add_char buf ' '; Buffer.add_string buf s
  | JInt n -> Buffer.add_char buf ' '; Buffer.add_string buf (Int64.to_string n)
  | JFloat f -> Buffer.add_char buf ' '; Buffer.add_string buf (Printf.sprintf "%g" f)
  | JBool b -> Buffer.add_char buf ' '; Buffer.add_string buf (if b then "true" else "false")
  | JNull -> () | JArray xs -> List.iter (collect_json buf) xs
  | JObject fs ->
      List.iter (fun (k, v) ->
        if k <> "title" && k <> "name" && k <> "text" && k <> "body" && k <> "content" && k <> "summary" then (Buffer.add_char buf ' '; Buffer.add_string buf k; Buffer.add_char buf ':');
        collect_json buf v) fs

let row_plain_text (r : Reconstruct.rel_row) =
  let b = Buffer.create 160 in
  (match Json_parser.parse r.payload with
  | Ok (JObject fs) -> (
      match (List.assoc_opt "title" fs, List.assoc_opt "text" fs) with
      | Some (JString t), Some (JString body) ->
          if String.starts_with ~prefix:t body then Buffer.add_string b body
          else (Buffer.add_string b t; Buffer.add_string b ": "; Buffer.add_string b body)
      | _, Some (JString body) -> Buffer.add_string b body
      | _ -> Buffer.add_string b r.key; Buffer.add_string b ": "; collect_json b (JObject fs))
  | Ok j -> Buffer.add_string b r.key; Buffer.add_string b ": "; collect_json b j
  | Error _ -> Buffer.add_string b r.key; Buffer.add_string b ": "; Buffer.add_string b r.payload);
  Semantic_bm25.clean_prose (Buffer.contents b)

let clean_span raw =
  let s = normalize_ws raw in
  match String.index_opt s ':' with
  | Some i when i > 0 && i < 36 && i + 2 < String.length s && s.[i + 1] = ' ' ->
      let rhs = String.trim (String.sub s (i + 2) (String.length s - i - 2)) in
      if String.length rhs >= 2 then rhs else s
  | _ -> s

let softmax_list = function
  | [] -> []
  | xs ->
      let mx = List.fold_left max neg_infinity xs in
      let es = List.map (fun v -> Stdlib.exp (v -. mx)) xs in
      let s = max 1e-12 (List.fold_left ( +. ) 0.0 es) in
      List.map (fun e -> e /. s) es
let merge_unique ~limit xs ys =
  let seen = Hashtbl.create 16 and out = ref [] in
  let push (r, via) = let id = (r.Reconstruct.entity_type, r.key) in if List.length !out < limit && not (Hashtbl.mem seen id) then (Hashtbl.add seen id (); out := (r, via) :: !out) in
  List.iter push xs; List.iter push ys; List.rev !out
let hybrid_candidates ?exclude ?(vec_reserve = 1) ~k ~bm25_hits ~rows ~vecs_opt ~qvec_opt ~vmodel_opt () =
  let tbl : (string * string, float * Reconstruct.rel_row * string) Hashtbl.t = Hashtbl.create 32 in
  let add r add_sc tag =
    let id = (r.Reconstruct.entity_type, r.key) in
    if exclude <> Some id then match Hashtbl.find_opt tbl id with None -> Hashtbl.replace tbl id (add_sc, r, tag) | Some (sc, _, prev) -> Hashtbl.replace tbl id (sc +. add_sc, r, (if prev = tag then tag else "hybrid"))
  in
  List.iteri (fun idx (r, _) -> add r (1.0 /. float_of_int (61 + idx)) "bm25") bm25_hits;
  let vec_hits = match (vecs_opt, qvec_opt, vmodel_opt) with
    | Some vecs, Some qv, Some mid -> (match Vector_index.search_rows vecs ~model_id:mid ~query_vector:qv ~k:(max 6 k) rows with Ok sr -> List.filter (fun (h : Vector_index.scored_row) -> exclude <> Some (h.row.entity_type, h.row.key)) sr.hits | Error _ -> [])
    | _ -> []
  in
  List.iteri (fun idx (h : Vector_index.scored_row) -> add h.row (0.65 /. float_of_int (61 + idx)) "vector") vec_hits;
  let ranked = Hashtbl.fold (fun _ v acc -> v :: acc) tbl [] |> List.sort (fun (a, _, _) (b, _, _) -> Float.compare b a) |> List.map (fun (_, r, via) -> (r, via)) in
  let vr = if vec_hits <> [] && k >= 4 then min vec_reserve 2 else 0 in
  let head = List.filteri (fun i _ -> i < k - vr) ranked in
  let vec_only = List.map (fun (h : Vector_index.scored_row) -> (h.row, "vector")) vec_hits in
  let out = merge_unique ~limit:k (merge_unique ~limit:k head (List.filteri (fun i _ -> i < vr) (List.filter (fun ((r : Reconstruct.rel_row), _) -> not (List.exists (fun ((hr : Reconstruct.rel_row), _) -> (hr.entity_type, hr.key) = (r.entity_type, r.key)) head)) vec_only))) ranked in
  if out <> [] then out else List.filter (fun (r : Reconstruct.rel_row) -> exclude <> Some (r.entity_type, r.key)) rows |> List.filteri (fun i _ -> i < k) |> List.map (fun r -> (r, "scan"))

let stored_neighbors ~widx ~limit (r : Reconstruct.rel_row) =
  let exp = Walk_index.expand ~direction:Graph_walk.Both ~limit ~include_payload:false widx ~start_type:r.entity_type ~start_key:r.key ~max_depth:1 in
  List.filter_map (fun (ns : Graph_walk.node_summary) ->
    if ns.entity_type = r.entity_type && ns.key = r.key then None
    else Option.map (fun nb -> (nb, "stored_edge")) (Walk_index.find_row widx ~entity_type:ns.entity_type ~key:ns.key)) exp.nodes

let create_session ?cache ?(use_vectors = true) ?known_at ?valid_at ?entity_type ?vectors store =
  let st = Disk_store.stats store in
  let known_at = Option.value known_at ~default:st.committed_lsn in
  let valid_at = Option.value valid_at ~default:Int64.max_int in
  let c = match cache with Some c -> c | None -> Snapshot_cache.create ~max_entries:1 () in
  let widx = (Snapshot_cache.get_walk c store ~known_at ~valid_at ~retraction_policy:Reconstruct.Reappear_earlier).walk in
  let snap = Walk_index.snapshot widx in
  let live_rows = match entity_type with Some t -> Walk_index.rows_of_type widx t | None -> snap.rows in
  let t0 = Unix.gettimeofday () in
  let bm25 = Semantic_bm25.create row_plain_text (Array.of_list live_rows) in
  let idx_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
  let vecs_opt =
    if not use_vectors then None
    else
      let v = match vectors with Some v -> v | None ->
        Vector_index.create ~path:(Filename.concat (Filename.dirname st.segment_path) "vectors.rcl") () in
      if Vector_index.spaces v = [] then None else Some v
  in
  { widx; live_rows; bm25; idx_ms; vecs_opt; known_at; valid_at }

let ask_session ?url ?bin ?(keys_only = false) ?(max_hops = 2) ?query_vector ?vector_model_id sess ~question =
  let t_all = Unix.gettimeofday () in
  if sess.live_rows = [] then
    Ok {
      question; status = "ABSENT_IN_SCOPE"; answer = "<ABSENT>"; answerable_prob = 0.0;
      span_conf = 0.0; certainty = 0.0; backtracked = false; model = "none";
      cold_started = false; model_boot_ms = 0.0; vectors_synced = 0; vector_sync_ms = sess.idx_ms;
      known_at = sess.known_at; valid_at = sess.valid_at; elapsed_ms = (Unix.gettimeofday () -. t_all) *. 1000.0;
      witnesses = []; top5 = []; deferred_frontier = []; hops = [];
    }
  else
    let* ep = Orn_client.ensure_ready ?url ?bin () in
    let vmodel_opt =
      match (vector_model_id, sess.vecs_opt) with
      | Some m, _ -> Some m | None, Some v -> (match Vector_index.spaces v with s :: _ -> Some s.model_id | [] -> None) | _ -> None
    in
    let vec_entries =
      match (sess.vecs_opt, vmodel_opt) with
      | Some v, Some mid -> (match List.find_opt (fun (s : Vector_index.space_stats) -> s.model_id = mid) (Vector_index.spaces v) with Some s -> s.entry_count | None -> 0)
      | _ -> 0
    in
    let qvec_eff =
      match (query_vector, sess.vecs_opt, vmodel_opt) with
      | Some _ as qv, _, _ -> qv
      | None, Some _, Some mid when mid = ep.Orn_client.model -> (
          match Orn_client.embed_batch ep [ trunc 280 question ] with Ok ([ v ], _) -> Some v | _ -> None)
      | _ -> None
    in
    let bm1 = Semantic_bm25.topk ~k:16 sess.bm25 question in
    let c1 = hybrid_candidates ~k:8 ~bm25_hits:bm1 ~rows:sess.live_rows ~vecs_opt:sess.vecs_opt
        ~qvec_opt:qvec_eff ~vmodel_opt () in
    let* s1_raw, ms1 = Orn_client.judge_candidates ep ~question (List.map (fun (r, _) -> trunc 380 (row_plain_text r)) c1) in
    let scored1 =
      List.map2 (fun ((r, via), (z, sig_p)) sp -> (r, via, z, sig_p, sp)) (List.combine c1 s1_raw) (softmax_list (List.map fst s1_raw))
      |> List.sort (fun (_, _, z1, _, _) (_, _, z2, _, _) -> Float.compare z2 z1)
    in
    let* r0, _, z0, sig0, p0 = match scored1 with x :: _ -> Ok x | [] -> Error "no candidates available" in
    let hop1_cert = if List.length scored1 <= 1 then min 0.99 sig0 else min 0.99 (0.65 *. p0 +. 0.35 *. sig0) in
    let hop1_trace = {
      hop = 1; from_key = None; elapsed_ms = ms1; selected_key = r0.key; selected_prob = p0;
      candidates = List.map (fun ((r : Reconstruct.rel_row), via, z, _, sp) ->
        { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; via; score = z; prob = sp; preview = trunc 96 (row_plain_text r) }) scored1;
    } in
    let use_beam2 = max_hops >= 2 && List.length scored1 >= 2 && p0 < 0.30 in
    let branches =
      if max_hops < 2 then []
      else if use_beam2 then
        let r1, _, z1, sig1, p1 = List.nth scored1 1 in
        [ (0, r0, z0, sig0, p0, 6); (1, r1, z1, sig1, p1, 6) ]
      else [ (0, r0, z0, sig0, p0, 8) ]
    in
    let hop2_work =
      List.concat_map (fun (bi, rb, zb, sigb, pb, k2) ->
        let raw_b = row_plain_text rb in
        let ev_prompt = trunc 340 raw_b and ev_full = trunc 900 raw_b in
        let edges = stored_neighbors ~widx:sess.widx ~limit:4 rb in
        let bm2 = Semantic_bm25.topk_bridge ~exclude:(rb.entity_type, rb.key) ~k:(k2 * 2) sess.bm25 ~question ~bridge_text:ev_full in
        let qv2 = match (sess.vecs_opt, vmodel_opt) with Some _, Some mid when mid = ep.Orn_client.model -> (match Orn_client.embed_batch ep [ trunc 280 (question ^ " " ^ ev_prompt) ] with Ok ([ v ], _) -> Some v | _ -> qvec_eff) | _ -> qvec_eff in
        let hyb = hybrid_candidates ~exclude:(rb.entity_type, rb.key) ~vec_reserve:0 ~k:k2 ~bm25_hits:bm2 ~rows:sess.live_rows ~vecs_opt:sess.vecs_opt ~qvec_opt:qv2 ~vmodel_opt () in
        List.map (fun (rc, via) -> (bi, rb, zb, sigb, pb, ev_prompt, rc, via)) (merge_unique ~limit:k2 edges hyb)) branches
    in
    let* best_pair, backtracked, p1_win, cert_walk, hop2_opt, top5_rows =
      if hop2_work = [] then
        Ok ([ r0 ], false, p0, hop1_cert, None, List.map (fun (r, _, _, _, _) -> r) scored1)
      else
        let rec eval_br acc ms_tot = function
          | [] -> Ok (List.rev acc, ms_tot)
          | (bi, rb, zb, sigb, pb, _) :: rest ->
              let items = List.filter (fun (b, _, _, _, _, _, _, _) -> b = bi) hop2_work in
              if items = [] then eval_br acc ms_tot rest
              else
                let ev = trunc 340 (row_plain_text rb) in
                let* res, ms = Orn_client.judge_candidates ep ~question ~known_fact:ev
                  (List.map (fun (_, _, _, _, _, _, rc, _) -> trunc 360 (row_plain_text rc)) items) in
                let ps = softmax_list (List.map fst res) in
                let joined = List.map2 (fun (_, _, _, _, _, _, rc, via) ((z2, sig2), p2) ->
                  (bi, rb, zb, sigb, pb, rc, via, z2, sig2, p2, 0.65 *. zb +. 0.35 *. z2)) items (List.combine res ps) in
                eval_br (List.rev_append joined acc) (ms_tot +. ms) rest
        in
        let* scored2, ms2 = eval_br [] 0.0 branches in
        let sorted2 = List.sort (fun (_, _, _, _, _, _, _, _, _, _, a) (_, _, _, _, _, _, _, _, _, _, b) -> Float.compare b a) scored2 in
        (* Deduplicate Hop-2 candidates across Beam-2 branches, keeping highest joint score *)
        let seen2 = Hashtbl.create 16 in
        let dedup2 = List.filter (fun (_, _, _, _, _, (r : Reconstruct.rel_row), _, _, _, _, _) ->
          let id = (r.entity_type, r.key) in
          if Hashtbl.mem seen2 id then false else (Hashtbl.add seen2 id (); true)) sorted2 in
        match dedup2 with
        | [] -> Ok ([ r0 ], false, p0, hop1_cert, None, List.map (fun (r, _, _, _, _) -> r) scored1)
        | (bi, rb, _, sigb, pb, rc, _, zc, sigc, pc, _) :: _ ->
        let cert = min 0.99 (max 0.01 (sqrt (pb *. pc) *. 0.65 +. 0.5 *. (sigb +. sigc) *. 0.35)) in
        let h2 = {
          hop = 2; from_key = Some rb.key; elapsed_ms = ms2; selected_key = rc.key; selected_prob = pc;
          candidates = List.filteri (fun i _ -> i < 8) dedup2 |> List.map (fun (_, _, _, _, _, (r : Reconstruct.rel_row), via, z, _, p, _) ->
            { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; via; score = z; prob = p; preview = trunc 96 (row_plain_text r) });
        } in
        let top5 = merge_unique ~limit:5 [ (rb, ""); (rc, "") ] (List.map (fun (_, _, _, _, _, r, _, _, _, _, _) -> (r, "")) dedup2) |> List.map fst in
        if zc < -0.35 then
          (* Hop-2 found no genuinely relevant bridge -> stay cleanly on Hop-1 winner *)
          Ok ([ r0 ], false, p0, hop1_cert, Some h2, merge_unique ~limit:5 [ (r0, "") ] (List.map (fun (r, _, _, _, _) -> (r, "")) scored1) |> List.map fst)
        else
          Ok ([ rb; rc ], bi > 0, pb, cert, Some h2, top5)
    in
    let* answer, answerable_prob, span_conf, win_rows, hops_used, certainty =
      if keys_only then
        let hops = match hop2_opt with Some h -> [ hop1_trace; h ] | None -> [ hop1_trace ] in
        Ok ("<KEYS_ONLY>", cert_walk, 0.0, best_pair, hops, cert_walk)
      else
        let* sp_win, win_rows, hops_used, certainty =
          match best_pair with
          | [ ra; rb ] when cert_walk >= 0.75 ->
              let pass2 = trunc 300 (row_plain_text ra) ^ " | " ^ trunc 300 (row_plain_text rb) in
              let* sp2 = Orn_client.extract_span ep ~question ~passage:pass2 in
              Ok (sp2, [ ra; rb ], (match hop2_opt with Some h -> [ hop1_trace; h ] | None -> [ hop1_trace ]), cert_walk)
          | [ ra; rb ] ->
              let* sp1 = Orn_client.extract_span ep ~question ~passage:(trunc 500 (row_plain_text r0)) in
              let pass2 = trunc 300 (row_plain_text ra) ^ " | " ^ trunc 300 (row_plain_text rb) in
              let* sp2 = Orn_client.extract_span ep ~question ~passage:pass2 in
              if (sp1.answerable_prob >= 0.78 && sp1.span_conf >= sp2.span_conf *. 1.10 && p1_win >= 0.60)
                 || (sp1.answerable_prob >= 0.80 && cert_walk < 0.65)
              then
                Ok (sp1, [ r0 ], [ hop1_trace ], min 0.99 (max p0 (0.5 *. sp1.answerable_prob +. 0.5 *. p0)))
              else
                Ok (sp2, [ ra; rb ], (match hop2_opt with Some h -> [ hop1_trace; h ] | None -> [ hop1_trace ]), cert_walk)
          | _ ->
              let* sp1 = Orn_client.extract_span ep ~question ~passage:(trunc 500 (row_plain_text r0)) in
              Ok (sp1, [ r0 ], [ hop1_trace ], cert_walk)
        in
        let eff_cert =
          if sp_win.answerable_prob >= 0.85 && certainty >= 0.30 then max certainty 0.45
          else if List.length win_rows = 1 && sp_win.answerable_prob >= 0.55 && p0 >= 0.30 then max certainty 0.43
          else certainty in
        let ans = if eff_cert >= 0.42 && sp_win.span <> "" && sp_win.answerable_prob >= 0.35 then clean_span sp_win.span else "<ABSTAIN>" in
        Ok (ans, sp_win.answerable_prob, sp_win.span_conf, win_rows, hops_used, eff_cert)
    in
    let status = if certainty >= 0.65 then "SUFFICIENT" else if certainty >= 0.42 then "EXPAND_FRONTIER" else "INCOMPLETE" in
    let top5_ids = List.map (fun (r : Reconstruct.rel_row) -> (r.entity_type, r.key)) top5_rows in
    let deferred = List.filter_map (fun (r, _, _, _, _) ->
      let id = (r.Reconstruct.entity_type, r.key) in if List.mem id top5_ids then None else Some id) scored1 |> List.filteri (fun i _ -> i < 3) in
    let witnesses = List.map (fun (r : Reconstruct.rel_row) ->
      { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; text = trunc 280 (row_plain_text r) }) win_rows in
    Ok {
      question; status; answer; answerable_prob; span_conf; certainty; backtracked;
      model = ep.model; cold_started = ep.cold_started; model_boot_ms = ep.boot_ms;
      vectors_synced = vec_entries; vector_sync_ms = sess.idx_ms;
      known_at = sess.known_at; valid_at = sess.valid_at; elapsed_ms = (Unix.gettimeofday () -. t_all) *. 1000.0;
      witnesses; top5 = top5_ids; deferred_frontier = deferred; hops = hops_used;
    }

let ask ?url ?bin ?use_vectors ?keys_only ?max_hops ?query_vector ?vector_model_id ?known_at ?valid_at ?entity_type ?vectors store ~question =
  let sess = create_session ?use_vectors ?known_at ?valid_at ?entity_type ?vectors store in
  ask_session ?url ?bin ?keys_only ?max_hops ?query_vector ?vector_model_id sess ~question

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
