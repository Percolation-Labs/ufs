(* UFS Data-Tier Semantic Ask: bitemporal snapshot + RaBitQ vectors + motif-aware
   stored refs + stemmed/fuzzy BM25 + learned 3-class cavity policy (adaptive 1-3 hops). *)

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
  if not ep.Orn_client.has_cavity then None
  else match Orn_client.check_cavity ep ~question ~evidence with Ok c -> Some c | Error _ -> None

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
    (* Learned 3-class Cavity / Stopping Gate + Structural Motif & Frontier-Before-Absence Laws *)
    let r0_edges = stored_neighbors ~widx:sess.widx ~limit:6 r0 in
    let r0_has_oblig = List.exists (fun (_, via, _) -> is_motif_via via) r0_edges in
    let r0_has_graph = List.exists (fun (_, via, _) -> via <> "next_section") r0_edges in
    let cav1 = maybe_cavity ep ~question ~evidence:(trunc 440 (row_plain_text r0)) in
    let early_stop_h1 =
      if r0_has_oblig && max_hops >= 2 then None
      else if r0_has_graph && max_hops >= 3 then None
      else
        let suff_thresh = if r0_has_graph then 0.85 else 0.60 in
        match cav1 with
        | Some c when c.state = "SUFFICIENT" && c.p_sufficient >= suff_thresh && z0 >= 0.0 ->
            Some (min 0.99 (max hop1_cert (max 0.68 (0.30 *. hop1_cert +. 0.70 *. min 0.99 (c.p_sufficient +. 0.15)))))
        | Some c when (not r0_has_graph) && c.p_absent >= 0.80 && z0 < -0.5 -> Some (min 0.35 (1.0 -. c.p_absent))
        | _ -> None
    in
    let use_beam2 = max_hops >= 2 && Option.is_none early_stop_h1 && List.length scored1 >= 2 && p0 < 0.30 in
    let branches =
      if max_hops < 2 || Option.is_some early_stop_h1 then []
      else if use_beam2 then let r1, _, z1, sig1, p1 = List.nth scored1 1 in [ (0, r0, z0, sig0, p0, 6); (1, r1, z1, sig1, p1, 6) ]
      else [ (0, r0, z0, sig0, p0, 8) ]
    in
    let hop2_work =
      List.concat_map (fun (bi, rb, zb, sigb, pb, k2) ->
        let raw_b = row_plain_text rb in
        let ev_prompt = trunc 340 raw_b and ev_full = trunc 900 raw_b in
        let edges_t = stored_neighbors ~widx:sess.widx ~limit:4 rb in
        let ek_map = Hashtbl.create 8 in
        List.iter (fun ((nr : Reconstruct.rel_row), _, eko) -> Option.iter (fun ek -> Hashtbl.replace ek_map (nr.entity_type, nr.key) ek) eko) edges_t;
        let edges = List.map (fun (nr, via, _) -> (nr, via)) edges_t in
        let bm2 = Semantic_bm25.topk_bridge ~exclude:(rb.entity_type, rb.key) ~k:(k2 * 2) sess.bm25 ~question ~bridge_text:ev_full in
        let qv2 = match (sess.vecs_opt, vmodel_opt) with Some _, Some mid when mid = ep.Orn_client.model -> (match Orn_client.embed_batch ep [ trunc 280 (question ^ " " ^ ev_prompt) ] with Ok ([ v ], _) -> Some v | _ -> qvec_eff) | _ -> qvec_eff in
        let hyb = hybrid_candidates ~exclude:(rb.entity_type, rb.key) ~vec_reserve:0 ~k:k2 ~bm25_hits:bm2 ~rows:sess.live_rows ~vecs_opt:sess.vecs_opt ~qvec_opt:qv2 ~vmodel_opt () in
        List.map (fun ((rc : Reconstruct.rel_row), via) -> (bi, rb, zb, sigb, pb, ev_prompt, rc, via, Hashtbl.find_opt ek_map (rc.entity_type, rc.key))) (merge_unique ~limit:k2 edges hyb)) branches
    in
    let* best_rows, backtracked, p1_win, cert_walk, extra_hops, top5_rows =
      match early_stop_h1 with
      | Some c1_cert -> Ok ([ r0 ], false, p0, c1_cert, [], List.filteri (fun i _ -> i < 5) (List.map (fun (r, _, _, _, _) -> r) scored1))
      | None when hop2_work = [] -> Ok ([ r0 ], false, p0, hop1_cert, [], List.filteri (fun i _ -> i < 5) (List.map (fun (r, _, _, _, _) -> r) scored1))
      | None ->
        let rec eval_br acc ms_tot = function
          | [] -> Ok (List.rev acc, ms_tot)
          | (bi, rb, zb, sigb, pb, _) :: rest ->
              let items = List.filter (fun (b, _, _, _, _, _, _, _, _) -> b = bi) hop2_work in
              if items = [] then eval_br acc ms_tot rest
              else
                let ev = trunc 340 (row_plain_text rb) in
                let* res, ms = Orn_client.judge_candidates ep ~question ~known_fact:ev (List.map (fun (_, _, _, _, _, _, rc, via, edge_kind) -> trunc 360 (edge_prompt_text ~anchor_key:rb.key ?edge_kind rc via)) items) in
                let ps = softmax_list (List.map fst res) in
                let joined = List.map2 (fun (_, _, _, _, _, _, rc, via, eko) ((z2, sig2), p2) -> (bi, rb, zb, sigb, pb, rc, via, eko, z2, sig2, p2, 0.65 *. zb +. 0.35 *. z2)) items (List.combine res ps) in
                eval_br (List.rev_append joined acc) (ms_tot +. ms) rest
        in
        let* scored2, ms2 = eval_br [] 0.0 branches in
        let sorted2 = List.sort (fun (_, _, _, _, _, _, _, _, _, _, _, a) (_, _, _, _, _, _, _, _, _, _, _, b) -> Float.compare b a) scored2 in
        let seen2 = Hashtbl.create 16 in
        let dedup2 = List.filter (fun (_, _, _, _, _, (r : Reconstruct.rel_row), _, _, _, _, _, _) ->
          let id = (r.entity_type, r.key) in if Hashtbl.mem seen2 id then false else (Hashtbl.add seen2 id (); true)) sorted2 in
        match dedup2 with
        | [] -> Ok ([ r0 ], false, p0, hop1_cert, [], List.filteri (fun i _ -> i < 5) (List.map (fun (r, _, _, _, _) -> r) scored1))
        | (bi, rb, _, sigb, pb, rc, via_c, eko_c, zc, sigc, pc, _) :: _ ->
            let oblig_opt = List.find_opt (fun (_, b, _, _, _, _, v, _, _, _, _, _) -> b.Reconstruct.key = rb.key && is_motif_via v) dedup2 in
            let bridge_opt =
              if max_hops >= 3 && zc < -0.35 then
                List.find_opt (fun (_, b, _, _, _, (r : Reconstruct.rel_row), v, _, _, _, _, _) ->
                  b.Reconstruct.key = rb.key && v = "stored_edge"
                  && stored_neighbors ~widx:sess.widx ~limit:2 r |> List.exists (fun ((n3 : Reconstruct.rel_row), _, _) -> n3.key <> rb.key)) dedup2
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
            let cert2 = min 0.99 (max 0.01 (sqrt (pb *. pc) *. 0.65 +. 0.5 *. (sigb +. sigc) *. 0.35)) in
            let h2 = {
              hop = 2; from_key = Some rb.key; elapsed_ms = ms2; selected_key = rc.key; selected_prob = pc;
              candidates = List.filteri (fun i _ -> i < 8) dedup2 |> List.map (fun (_, _, _, _, _, (r : Reconstruct.rel_row), via, _, z, _, p, _) ->
                { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; via; score = z; prob = p; preview = trunc 96 (row_plain_text r) });
            } in
            let extra_obligs =
              List.filter_map (fun (_, b, _, _, _, (r : Reconstruct.rel_row), v, _, _, _, _, _) ->
                if b.Reconstruct.key = rb.key && r.key <> rc.key && is_motif_via v then Some (r, v) else None) dedup2
              |> List.filteri (fun i _ -> i < 2)
            in
            let has_dispute =
              let all_vs = via_c :: List.map snd extra_obligs in
              List.exists (fun v -> v = "motif:verifies") all_vs
              && List.exists (fun v -> v = "motif:refutes" || v = "motif:contradicts") all_vs
            in
            let base_wits = rb :: rc :: List.map fst extra_obligs in
            let top5_2 = merge_unique ~limit:5 (List.map (fun r -> (r, "")) base_wits) (List.map (fun (_, _, _, _, _, r, _, _, _, _, _, _) -> (r, "")) dedup2) |> List.map fst in
            let accept_h2 = forced_motif || zc >= -0.35 || (via_c = "stored_edge" && pc >= 0.45 && zc >= -2.2) in
            if not accept_h2 then
              let c_adj = match cav1 with
                | Some c when c.p_absent >= 0.60 -> min 0.38 (1.0 -. c.p_absent)
                | Some c when c.state = "SUFFICIENT" && c.p_sufficient >= 0.44 && z0 >= 0.0 ->
                    min 0.99 (max hop1_cert (max 0.66 (0.30 *. hop1_cert +. 0.70 *. min 0.95 (c.p_sufficient +. 0.20))))
                | Some c when c.p_sufficient < 0.25 -> min hop1_cert 0.40
                | _ -> hop1_cert
              in
              Ok ([ r0 ], false, p0, c_adj, [ h2 ], merge_unique ~limit:5 [ (r0, "") ] (List.map (fun (r, _, _, _, _) -> (r, "")) scored1) |> List.map fst)
            else
              let cal_with_cavity ~dispute base_c cav =
                let v = match cav with
                  | Some c when c.Orn_client.p_absent >= 0.60 -> min 0.38 (1.0 -. c.p_absent)
                  | Some c when c.p_absent >= 0.35 && c.p_sufficient < 0.65 -> min base_c 0.58
                  | Some c when c.state = "SUFFICIENT" && c.p_sufficient >= 0.55 && c.p_absent <= 0.25 ->
                      min 0.99 (max base_c (max 0.68 (0.20 *. base_c +. 0.80 *. min 0.99 (c.p_sufficient +. 0.15))))
                  | Some c when c.state = "SUFFICIENT" && c.p_sufficient >= 0.44 && c.p_cavity_expand <= 0.35 && c.p_absent <= 0.25 ->
                      min 0.99 (max base_c (0.30 *. base_c +. 0.70 *. min 0.95 (c.p_sufficient +. 0.22)))
                  | Some c when c.p_cavity_expand >= 0.75 && c.p_sufficient < 0.10 -> min base_c 0.58
                  | _ -> base_c
                in
                if dispute then min 0.62 (max 0.48 v) else v
              in
              let ev12 = trunc 170 (row_plain_text rb) ^ " | " ^ trunc 195 (edge_prompt_text ~anchor_key:rb.key ?edge_kind:eko_c rc via_c) in
              let cav2 = maybe_cavity ep ~question ~evidence:ev12 in
              let cert2_cal = cal_with_cavity ~dispute:has_dispute cert2 cav2 in
              let excl2 = List.map (fun (r : Reconstruct.rel_row) -> (r.entity_type, r.key)) base_wits in
              let edges3_t = stored_neighbors ~widx:sess.widx ~limit:6 rc |> List.filter (fun ((r : Reconstruct.rel_row), _, _) -> not (List.mem (r.entity_type, r.key) excl2)) in
              let ek3_map = Hashtbl.create 8 in
              List.iter (fun ((nr : Reconstruct.rel_row), _, eko) -> Option.iter (fun ek -> Hashtbl.replace ek3_map (nr.entity_type, nr.key) ek) eko) edges3_t;
              let edges3 = List.map (fun (nr, via, _) -> (nr, via)) edges3_t in
              let rc_has_oblig = List.exists (fun (_, v) -> is_motif_via v) edges3 in
              let cav2_suff = match cav2 with Some c -> c.p_sufficient >= 0.78 | None -> false in
              let want_h3 = max_hops >= 3 && (rc_has_oblig || ((not cav2_suff) && (edges3 <> [] || match cav2 with Some c -> c.p_cavity_expand >= 0.50 | None -> true))) in
              if not want_h3 then Ok (base_wits, bi > 0, pb, cert2_cal, [ h2 ], top5_2)
              else
                let raw_c = row_plain_text rc in
                let bm3 = Semantic_bm25.topk_bridge ~exclude:(rc.entity_type, rc.key) ~k:12 sess.bm25 ~question ~bridge_text:(trunc 900 raw_c) |> List.filter (fun ((r : Reconstruct.rel_row), _) -> not (List.mem (r.entity_type, r.key) excl2)) |> List.map (fun (r, _) -> (r, "bm25")) in
                let c3 = merge_unique ~limit:6 edges3 bm3 in
                if c3 = [] then Ok (base_wits, bi > 0, pb, cert2_cal, [ h2 ], top5_2)
                else
                  let* s3_raw, ms3 = Orn_client.judge_candidates ep ~question ~known_fact:ev12 (List.map (fun ((r : Reconstruct.rel_row), via) -> trunc 340 (edge_prompt_text ~anchor_key:rc.key ?edge_kind:(Hashtbl.find_opt ek3_map (r.entity_type, r.key)) r via)) c3) in
                  let scored3 = List.map2 (fun ((r, via), (z, sp)) p -> (r, via, z, sp, p)) (List.combine c3 s3_raw) (softmax_list (List.map fst s3_raw)) |> List.sort (fun (_, _, a, _, _) (_, _, b, _, _) -> Float.compare b a) in
                  match scored3 with
                  | (rd, via3, zd, sigd, pd) :: _ when zd >= -0.25 || is_motif_via via3 || (via3 = "stored_edge" && pd >= 0.35 && zd >= -3.8) ->
                      let h3 = { hop = 3; from_key = Some rc.key; elapsed_ms = ms3; selected_key = rd.key; selected_prob = pd;
                        candidates = List.map (fun ((r : Reconstruct.rel_row), via, z, _, p) -> { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; via; score = z; prob = p; preview = trunc 96 (row_plain_text r) }) scored3 } in
                      let top5_3 = merge_unique ~limit:5 (List.map (fun r -> (r, "")) (base_wits @ [ rd ])) (List.map (fun (r, _, _, _, _) -> (r, "")) scored3) |> List.map fst in
                      let ev123 =
                        trunc 110 (row_plain_text rb) ^ " | "
                        ^ trunc 125 (edge_prompt_text ~anchor_key:rb.key ?edge_kind:eko_c rc via_c) ^ " | "
                        ^ trunc 145 (edge_prompt_text ~anchor_key:rc.key ?edge_kind:(Hashtbl.find_opt ek3_map (rd.entity_type, rd.key)) rd via3)
                      in
                      let cav3 = maybe_cavity ep ~question ~evidence:ev123 in
                      let cert3_raw = min 0.99 (max cert2_cal (0.5 *. cert2_cal +. 0.5 *. max sigd pd)) in
                      let cert3 = cal_with_cavity ~dispute:has_dispute cert3_raw cav3 in
                      Ok (base_wits @ [ rd ], bi > 0, pb, cert3, [ h2; h3 ], top5_3)
                  | _ -> Ok (base_wits, bi > 0, pb, cert2_cal, [ h2 ], top5_2)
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
              if (sp1.answerable_prob >= 0.78 && sp1.span_conf >= sp2.span_conf *. 1.10 && p1_win >= 0.60)
                 || (sp1.answerable_prob >= 0.80 && cert_walk < 0.65)
              then Ok (sp1, [ r0 ], [ hop1_trace ], min 0.99 (max p0 (0.5 *. sp1.answerable_prob +. 0.5 *. p0)))
              else Ok (sp2, [ ra; rb ], hops_all, cert_walk)
          | _ :: _ :: _ as rs ->
              let pass = String.concat " | " (List.map (fun r -> trunc 220 (row_plain_text r)) rs) in
              let* sp = Orn_client.extract_span ep ~question ~passage:pass in
              Ok (sp, rs, hops_all, cert_walk)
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
    let deferred = List.filter_map (fun (r, _, _, _, _) -> let id = (r.Reconstruct.entity_type, r.key) in if List.mem id top5_ids then None else Some id) scored1 |> List.filteri (fun i _ -> i < 3) in
    let witnesses = List.map (fun (r : Reconstruct.rel_row) -> { entity_type = r.entity_type; key = r.key; rev = r.rev; lsn = r.lsn; text = trunc 280 (row_plain_text r) }) win_rows in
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
