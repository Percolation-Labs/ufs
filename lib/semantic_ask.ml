(* UFS Data-Tier Semantic Ask: bitemporal snapshot + RaBitQ vectors + motif-aware
   stored refs + stemmed/fuzzy BM25 + recursive cavity-guided graph traversal. *)

open Semantic_motifs

type candidate_trace = Semantic_ask_json.candidate_trace = {
  entity_type : string; key : string; rev : int64; lsn : int64;
  via : string; score : float; prob : float; preview : string;
}
type hop_trace = Semantic_ask_json.hop_trace = {
  hop : int; from_key : string option; elapsed_ms : float;
  candidates : candidate_trace list; selected_key : string; selected_prob : float;
}
type witness = Semantic_ask_json.witness = { entity_type : string; key : string; rev : int64; lsn : int64; text : string }
type ask_result = Semantic_ask_json.ask_result = {
  question : string; status : string; answer : string; answerable_prob : float;
  span_conf : float; certainty : float; backtracked : bool; model : string;
  cold_started : bool; model_boot_ms : float; vectors_synced : int; vector_sync_ms : float;
  known_at : int64; valid_at : int64; elapsed_ms : float;
  witnesses : witness list; top5 : (string * string) list;
  deferred_frontier : (string * string) list; hops : hop_trace list;
}

type session = { widx : Walk_index.t; live_rows : Reconstruct.rel_row list; bm25 : Semantic_bm25.t; idx_ms : float; vecs_opt : Vector_index.t option; known_at : int64; valid_at : int64 }

let ( let* ) = Result.bind
let trunc = Semantic_bm25.utf8_trunc
let row_plain_text = Semantic_motifs.row_plain_text
let to_json = Semantic_ask_json.to_json
let of_json = Semantic_ask_json.of_json

let maybe_cavity ep ~question ~evidence =
  if not ep.Orn_client.has_cavity then None else Result.to_option (Orn_client.check_cavity ep ~question ~evidence)

let create_session ?cache ?(use_vectors = true) ?known_at ?valid_at ?entity_type ?vectors store =
  let st = Disk_store.stats store in
  let known_at = Option.value known_at ~default:st.committed_lsn in
  let valid_at = Option.value valid_at ~default:Int64.max_int in
  let c = match cache with Some c -> c | None -> Snapshot_cache.create ~max_entries:1 () in
  let widx = (Snapshot_cache.get_walk c store ~known_at ~valid_at ~retraction_policy:Reconstruct.Reappear_earlier).walk in
  let snap = Walk_index.snapshot widx in
  let live_rows = match entity_type with Some t -> Walk_index.rows_of_type widx t | None -> snap.rows in
  let t0 = Unix.gettimeofday () in
  let rows_arr = Array.of_list live_rows in
  let bm25 =
    if valid_at = Int64.max_int && Option.is_none entity_type && known_at = st.committed_lsn then
      let cache_path = Filename.concat (Filename.dirname st.segment_path) "bm25.rcl" in
      let fingerprint = Printf.sprintf "%s:%s:%Ld:%d" st.lineage st.stream known_at (Array.length rows_arr) in
      Semantic_bm25.create_cached ~cache_path ~fingerprint row_plain_text rows_arr
    else Semantic_bm25.create row_plain_text rows_arr
  in
  let idx_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
  let vecs_opt =
    if not use_vectors then None
    else
      let v = match vectors with Some v -> v | None ->
        Vector_index.create ~path:(Filename.concat (Filename.dirname st.segment_path) "vectors.rcl") () in
      if Vector_index.spaces v = [] then None else Some v
  in
  { widx; live_rows; bm25; idx_ms; vecs_opt; known_at; valid_at }

let ask_session ?url ?bin ?(keys_only = false) ?(max_hops = 6) ?query_vector ?vector_model_id sess ~question =
  let t_all = Unix.gettimeofday () in
  let max_hops = max 1 max_hops in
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
    let vmodel_opt = match (vector_model_id, sess.vecs_opt) with Some m, _ -> Some m | None, Some v -> (match Vector_index.spaces v with s :: _ -> Some s.model_id | [] -> None) | _ -> None in
    let vec_entries = match (sess.vecs_opt, vmodel_opt) with Some v, Some mid -> (match List.find_opt (fun (s : Vector_index.space_stats) -> s.model_id = mid) (Vector_index.spaces v) with Some s -> s.entry_count | None -> 0) | _ -> 0 in
    let qvec_eff = match (query_vector, sess.vecs_opt, vmodel_opt) with
      | Some _ as qv, _, _ -> qv
      | None, Some _, Some mid when mid = ep.Orn_client.model -> (match Orn_client.embed_batch ep [ trunc 280 question ] with Ok ([ v ], _) -> Some v | _ -> None)
      | _ -> None
    in
    let bm1 = Semantic_bm25.topk ~k:16 sess.bm25 question in
    let c1 = hybrid_candidates ~k:8 ~bm25_hits:bm1 ~rows:sess.live_rows ~vecs_opt:sess.vecs_opt ~qvec_opt:qvec_eff ~vmodel_opt () in
    let* s1_raw, ms1 = Orn_client.judge_candidates ep ~question (List.map (fun (r, _) -> trunc 380 (row_plain_text r)) c1) in
    let scored1 =
      List.map2 (fun ((r : Reconstruct.rel_row), via) (z, sig_p) ->
        let rank_z = if key_in_question ~question r.key then z +. 2.5 else z in
        (r, via, z, sig_p, rank_z)) c1 s1_raw
      |> fun xs ->
        let ps = softmax_list (List.map (fun (_, _, _, _, rz) -> rz) xs) in
        List.map2 (fun (r, via, z, sig_p, rz) sp -> (r, via, z, sig_p, sp, rz)) xs ps
      |> List.sort (fun (_, _, _, _, _, a) (_, _, _, _, _, b) -> Float.compare b a)
      |> List.map (fun (r, via, z, sig_p, sp, _) -> (r, via, z, sig_p, sp))
    in
    let* r0, _, z0, sig0, p0 = match scored1 with x :: _ -> Ok x | [] -> Error "no candidates available" in
    let hop1_cert = if List.length scored1 <= 1 then min 0.99 sig0 else min 0.99 (0.65 *. p0 +. 0.35 *. sig0) in
    let hop1_trace = {
      hop = 1; from_key = None; elapsed_ms = ms1; selected_key = r0.key; selected_prob = p0;
      candidates = List.map (fun ((r : Reconstruct.rel_row), via, z, _, sp) ->
        { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; via; score = z; prob = sp; preview = trunc 96 (row_plain_text r) }) scored1;
    } in
    let top5_h1 = List.filteri (fun i _ -> i < 5) (List.map (fun (r, _, _, _, _) -> r) scored1) in
    let r0_edges = stored_neighbors ~widx:sess.widx ~limit:6 r0 in
    let r0_has_oblig = List.exists (fun (_, via, _) -> is_motif_via via) r0_edges in
    let r0_has_graph = List.exists (fun (_, via, _) -> via <> "next_section") r0_edges in
    let cav1 = maybe_cavity ep ~question ~evidence:(trunc 440 (row_plain_text r0)) in
    let early_stop_h1 =
      if r0_has_oblig && max_hops >= 2 then None
      else
        let suff_thresh = if r0_has_graph then 0.85 else 0.60 in
        match cav1 with
        | Some c when c.state = "SUFFICIENT" && c.p_sufficient >= suff_thresh && z0 >= 0.0 ->
            Some (min 0.99 (max hop1_cert (max 0.68 (0.30 *. hop1_cert +. 0.70 *. min 0.99 (c.p_sufficient +. 0.15)))))
        | Some c when (not r0_has_graph) && c.p_absent >= 0.80 && z0 < -0.5 -> Some (min 0.35 (1.0 -. c.p_absent))
        | _ -> None
    in
    let rec walk_hop ~hop ~branches ~root_opt ~steps_rev ~wits_rev ~visited ~has_dispute ~backtracked ~p1_win ~cur_cert ~hops_rev ~top5 =
      let work =
        List.concat_map (fun (bi, (rb : Reconstruct.rel_row), zb, sigb, pb, k_hop) ->
          let raw_b = row_plain_text rb in
          let edges_t = stored_neighbors ~widx:sess.widx ~limit:6 rb
            |> List.filter (fun ((nr : Reconstruct.rel_row), _, _) -> not (List.mem (nr.entity_type, nr.key) visited)) in
          let ek_map = Hashtbl.create 8 in
          List.iter (fun ((nr : Reconstruct.rel_row), _, eko) -> Option.iter (fun ek -> Hashtbl.replace ek_map (nr.entity_type, nr.key) ek) eko) edges_t;
          let edges = List.map (fun (nr, via, _) -> (nr, via)) edges_t in
          let bm = Semantic_bm25.topk_bridge ~exclude:(rb.entity_type, rb.key) ~k:(k_hop * 2) sess.bm25 ~question ~bridge_text:(trunc 900 raw_b)
            |> List.filter (fun ((r : Reconstruct.rel_row), _) -> not (List.mem (r.entity_type, r.key) visited)) in
          let cands =
            if hop = 2 then
              let qv2 = match (sess.vecs_opt, vmodel_opt) with Some _, Some mid when mid = ep.Orn_client.model -> (match Orn_client.embed_batch ep [ trunc 280 (question ^ " " ^ trunc 340 raw_b) ] with Ok ([ v ], _) -> Some v | _ -> qvec_eff) | _ -> qvec_eff in
              let hyb = hybrid_candidates ~exclude:(rb.entity_type, rb.key) ~vec_reserve:0 ~k:k_hop ~bm25_hits:bm ~rows:sess.live_rows ~vecs_opt:sess.vecs_opt ~qvec_opt:qv2 ~vmodel_opt () in
              merge_unique ~limit:k_hop edges hyb
            else merge_unique ~limit:k_hop edges (List.map (fun (r, _) -> (r, "bm25")) bm)
          in
          List.map (fun ((rc : Reconstruct.rel_row), via) -> (bi, rb, zb, sigb, pb, rc, via, Hashtbl.find_opt ek_map (rc.entity_type, rc.key))) cands) branches
      in
      if work = [] then Ok (List.rev wits_rev, backtracked, p1_win, cur_cert, List.rev hops_rev, top5)
      else
        let rec eval_br acc ms_tot = function
          | [] -> Ok (List.rev acc, ms_tot)
          | (bi, rb, zb, sigb, pb, _) :: rest ->
              let items = List.filter (fun (b, _, _, _, _, _, _, _) -> b = bi) work in
              if items = [] then eval_br acc ms_tot rest
              else
                let known_fact = match root_opt with Some rt -> format_chain_evidence ~root:rt (List.rev steps_rev) | None -> trunc 340 (row_plain_text rb) in
                let* res, ms = Orn_client.judge_candidates ep ~question ~known_fact (List.map (fun (_, _, _, _, _, rc, via, edge_kind) -> trunc 360 (edge_prompt_text ~anchor_key:rb.key ?edge_kind rc via)) items) in
                let ps = softmax_list (List.map fst res) in
                let joined = List.map2 (fun (_, _, _, _, _, rc, via, eko) ((z2, sig2), p2) ->
                  let rank_sc = if hop = 2 then 0.65 *. zb +. 0.35 *. z2 else z2 in
                  (bi, rb, zb, sigb, pb, rc, via, eko, z2, sig2, p2, rank_sc)) items (List.combine res ps) in
                eval_br (List.rev_append joined acc) (ms_tot +. ms) rest
        in
        let* scored, ms_h = eval_br [] 0.0 branches in
        let sorted = List.sort (fun (_, _, _, _, _, _, _, _, _, _, _, a) (_, _, _, _, _, _, _, _, _, _, _, b) -> Float.compare b a) scored in
        let seen = Hashtbl.create 16 in
        let dedup = List.filter (fun (_, _, _, _, _, (r : Reconstruct.rel_row), _, _, _, _, _, _) ->
          let id = (r.entity_type, r.key) in if Hashtbl.mem seen id then false else (Hashtbl.add seen id (); true)) sorted in
        match dedup with
        | [] -> Ok (List.rev wits_rev, backtracked, p1_win, cur_cert, List.rev hops_rev, top5)
        | (bi, rb, _, sigb, pb, rc, via_c, eko_c, zc, sigc, pc, _) :: _ ->
            let oblig_opt = List.find_opt (fun (_, b, _, _, _, _, v, _, _, _, _, _) -> b.Reconstruct.key = rb.key && is_motif_via v) dedup in
            let bridge_opt =
              let is_unlinked = via_c <> "stored_edge" && not (is_motif_via via_c) in
              if hop < max_hops && (zc < -0.35 || is_unlinked) then
                List.find_opt (fun (_, b, _, _, _, (r : Reconstruct.rel_row), v, _, _, _, _, _) ->
                  b.Reconstruct.key = rb.key && v = "stored_edge"
                  && stored_neighbors ~widx:sess.widx ~limit:3 r
                     |> List.exists (fun ((nr : Reconstruct.rel_row), _, _) -> nr.key <> rb.key && not (List.mem (nr.entity_type, nr.key) visited))) dedup
              else None
            in
            let bi, rb, sigb, pb, rc, via_c, eko_c, zc, sigc, pc, forced_motif =
              match (oblig_opt, bridge_opt) with
              | Some (obi, orb, _, osigb, opb, orc, ov, oek, ozc, osigc, opc, _), _ when not (is_motif_via via_c) || zc < -0.35 ->
                  (obi, orb, osigb, opb, orc, ov, oek, max ozc 0.0, osigc, opc, true)
              | None, Some (obi, orb, _, osigb, opb, orc, ov, oek, ozc, osigc, opc, _) ->
                  (obi, orb, osigb, opb, orc, ov, oek, ozc, osigc, opc, true)
              | _ -> (bi, rb, sigb, pb, rc, via_c, eko_c, zc, sigc, pc, is_motif_via via_c)
            in
            let h_trace = {
              hop; from_key = Some rb.key; elapsed_ms = ms_h; selected_key = rc.key; selected_prob = pc;
              candidates = List.filteri (fun i _ -> i < 8) dedup |> List.map (fun (_, _, _, _, _, (r : Reconstruct.rel_row), via, _, z, _, p, _) ->
                { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; via; score = z; prob = p; preview = trunc 96 (row_plain_text r) });
            } in
            let extra_obligs =
              List.filter_map (fun (_, b, _, _, _, (r : Reconstruct.rel_row), v, _, _, _, _, _) ->
                if b.Reconstruct.key = rb.key && r.key <> rc.key && is_motif_via v then Some (r, v) else None) dedup
              |> List.filteri (fun i _ -> i < 2)
            in
            let dispute_now =
              has_dispute ||
              let all_vs = via_c :: List.map snd extra_obligs in
              List.exists (fun v -> v = "motif:verifies") all_vs
              && List.exists (fun v -> v = "motif:refutes" || v = "motif:contradicts") all_vs
            in
            let accept = forced_motif || zc >= -0.35 || (via_c = "stored_edge" && pc >= 0.35 && zc >= -3.8) in
            if not accept then
              if hop = 2 then
                let c_adj = match cav1 with
                  | Some c when c.p_absent >= 0.60 -> min 0.38 (1.0 -. c.p_absent)
                  | Some c when c.state = "SUFFICIENT" && c.p_sufficient >= 0.44 && z0 >= 0.0 ->
                      min 0.99 (max hop1_cert (max 0.66 (0.30 *. hop1_cert +. 0.70 *. min 0.95 (c.p_sufficient +. 0.20))))
                  | Some c when c.p_sufficient < 0.25 -> min hop1_cert 0.40
                  | _ -> hop1_cert
                in
                Ok ([ r0 ], false, p0, c_adj, [ h_trace ], merge_unique ~limit:5 [ (r0, "") ] (List.map (fun r -> (r, "")) top5_h1) |> List.map fst)
              else Ok (List.rev wits_rev, backtracked, p1_win, cur_cert, List.rev hops_rev, top5)
            else
              let root = match root_opt with Some rt -> rt | None -> rb in
              let steps_rev' = (rb.key, eko_c, rc, via_c) :: steps_rev in
              let added_wits = rc :: List.map fst extra_obligs in
              let wits_rev' = List.rev_append added_wits (if hop = 2 then [ rb ] else wits_rev) in
              let added_ids = List.map (fun (r : Reconstruct.rel_row) -> (r.entity_type, r.key)) (if hop = 2 then rb :: added_wits else added_wits) in
              let visited' = added_ids @ visited in
              let top5' = merge_unique ~limit:5 (List.map (fun r -> (r, "")) (List.rev wits_rev')) (List.map (fun (_, _, _, _, _, r, _, _, _, _, _, _) -> (r, "")) dedup) |> List.map fst in
              let ev_chain = format_chain_evidence ~root (List.rev steps_rev') in
              let cav = maybe_cavity ep ~question ~evidence:ev_chain in
              let cert_raw =
                if hop = 2 then min 0.99 (max 0.01 (sqrt (pb *. pc) *. 0.65 +. 0.5 *. (sigb +. sigc) *. 0.35))
                else min 0.99 (max cur_cert (0.5 *. cur_cert +. 0.5 *. max sigc pc))
              in
              let cert_cal = cal_with_cavity ~dispute:dispute_now cert_raw cav in
              let next_edges = stored_neighbors ~widx:sess.widx ~limit:6 rc
                |> List.filter (fun ((r : Reconstruct.rel_row), _, _) -> not (List.mem (r.entity_type, r.key) visited')) in
              let rc_has_oblig = List.exists (fun (_, v, _) -> is_motif_via v) next_edges in
              let cav_suff = match cav with Some c -> c.state = "SUFFICIENT" && c.p_sufficient >= 0.72 && c.p_absent <= 0.25 | None -> false in
              let cav_abs = match cav with Some c -> c.p_absent >= 0.65 | None -> false in
              let bt' = backtracked || (hop = 2 && bi > 0) in
              let p1w' = if hop = 2 then pb else p1_win in
              let hops_rev' = h_trace :: hops_rev in
              let want_next = hop < max_hops && (rc_has_oblig || ((not cav_suff) && (next_edges <> [] || ((not cav_abs) && match cav with Some c -> c.p_cavity_expand >= 0.50 | None -> hop < 3)))) in
              if not want_next then Ok (List.rev wits_rev', bt', p1w', cert_cal, List.rev hops_rev', top5')
              else
                walk_hop ~hop:(hop + 1) ~branches:[ (0, rc, zc, sigc, pc, 6) ] ~root_opt:(Some root)
                  ~steps_rev:steps_rev' ~wits_rev:wits_rev' ~visited:visited' ~has_dispute:dispute_now
                  ~backtracked:bt' ~p1_win:p1w' ~cur_cert:cert_cal ~hops_rev:hops_rev' ~top5:top5'
    in
    let* best_rows, backtracked, p1_win, cert_walk, extra_hops, top5_rows =
      match early_stop_h1 with
      | Some c1_cert -> Ok ([ r0 ], false, p0, c1_cert, [], top5_h1)
      | None when max_hops < 2 -> Ok ([ r0 ], false, p0, hop1_cert, [], top5_h1)
      | None ->
          let branches2 =
            if List.length scored1 >= 2 && p0 < 0.30 then
              let r1, _, z1, sig1, p1 = List.nth scored1 1 in [ (0, r0, z0, sig0, p0, 6); (1, r1, z1, sig1, p1, 6) ]
            else [ (0, r0, z0, sig0, p0, 8) ]
          in
          walk_hop ~hop:2 ~branches:branches2 ~root_opt:None ~steps_rev:[] ~wits_rev:[ r0 ]
            ~visited:[] ~has_dispute:false ~backtracked:false ~p1_win:p0 ~cur_cert:hop1_cert ~hops_rev:[] ~top5:top5_h1
    in
    let hops_all = hop1_trace :: extra_hops in
    let* answer, answerable_prob, span_conf, win_rows, hops_used, certainty =
      if keys_only then Ok ("<KEYS_ONLY>", cert_walk, 0.0, best_rows, hops_all, cert_walk)
      else
        let* sp_win, win_rows, hops_used, certainty =
          match best_rows with
          | [ ra; rb ] when cert_walk >= 0.75 ->
              let* sp2 = Orn_client.extract_span ep ~question ~passage:(trunc 300 (row_plain_text ra) ^ " | " ^ trunc 300 (row_plain_text rb)) in
              Ok (sp2, [ ra; rb ], hops_all, cert_walk)
          | [ ra; rb ] ->
              let* sp1 = Orn_client.extract_span ep ~question ~passage:(trunc 500 (row_plain_text r0)) in
              let* sp2 = Orn_client.extract_span ep ~question ~passage:(trunc 300 (row_plain_text ra) ^ " | " ^ trunc 300 (row_plain_text rb)) in
              if (sp1.answerable_prob >= 0.78 && sp1.span_conf >= sp2.span_conf *. 1.10 && p1_win >= 0.60) || (sp1.answerable_prob >= 0.80 && cert_walk < 0.65)
              then Ok (sp1, [ r0 ], [ hop1_trace ], min 0.99 (max p0 (0.5 *. sp1.answerable_prob +. 0.5 *. p0)))
              else Ok (sp2, [ ra; rb ], hops_all, cert_walk)
          | _ :: _ :: _ as rs ->
              let* sp = Orn_client.extract_span ep ~question ~passage:(String.concat " | " (List.map (fun r -> trunc 200 (row_plain_text r)) rs)) in
              Ok (sp, rs, hops_all, cert_walk)
          | _ -> let* sp1 = Orn_client.extract_span ep ~question ~passage:(trunc 500 (row_plain_text r0)) in Ok (sp1, [ r0 ], [ hop1_trace ], cert_walk)
        in
        let eff_cert = if sp_win.answerable_prob >= 0.85 && certainty >= 0.30 then max certainty 0.45 else if List.length win_rows = 1 && sp_win.answerable_prob >= 0.55 && p0 >= 0.30 then max certainty 0.43 else certainty in
        let ans = if eff_cert >= 0.42 && sp_win.span <> "" && sp_win.answerable_prob >= 0.35 then clean_span sp_win.span else "<ABSTAIN>" in
        Ok (ans, sp_win.answerable_prob, sp_win.span_conf, win_rows, hops_used, eff_cert)
    in
    let status = if certainty >= 0.65 then "SUFFICIENT" else if certainty >= 0.42 then "EXPAND_FRONTIER" else "INCOMPLETE" in
    let top5_ids = List.map (fun (r : Reconstruct.rel_row) -> (r.entity_type, r.key)) top5_rows in
    let deferred = List.filter_map (fun (r, _, _, _, _) -> let id = (r.Reconstruct.entity_type, r.key) in if List.mem id top5_ids then None else Some id) scored1 |> List.filteri (fun i _ -> i < 3) in
    let witnesses = List.map (fun (r : Reconstruct.rel_row) -> { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; text = trunc 280 (row_plain_text r) }) win_rows in
    Ok {
      question; status; answer; answerable_prob; span_conf; certainty; backtracked; model = ep.model;
      cold_started = ep.cold_started; model_boot_ms = ep.boot_ms; vectors_synced = vec_entries; vector_sync_ms = sess.idx_ms;
      known_at = sess.known_at; valid_at = sess.valid_at; elapsed_ms = (Unix.gettimeofday () -. t_all) *. 1000.0;
      witnesses; top5 = top5_ids; deferred_frontier = deferred; hops = hops_used;
    }

let ask ?url ?bin ?use_vectors ?keys_only ?max_hops ?query_vector ?vector_model_id ?known_at ?valid_at ?entity_type ?vectors store ~question =
  let sess = create_session ?use_vectors ?known_at ?valid_at ?entity_type ?vectors store in
  ask_session ?url ?bin ?keys_only ?max_hops ?query_vector ?vector_model_id sess ~question
