(* Structural graph-motif helpers, obligation-edge detection, edge-annotated
   candidate formatting, and BM25 + RaBitQ hybrid RRF candidate fusion. *)

open Http_json

let is_obligation_edge k =
  match String.lowercase_ascii k with
  | "unless" | "overrides" | "refutes" | "contradicts" | "verifies" | "requires" | "blocked_by" | "supersedes" -> true
  | _ -> false

let is_motif_via via = String.starts_with ~prefix:"motif:" via

let key_in_question ~question key =
  let kl = String.length key in
  if kl < 4 || String.starts_with ~prefix:"ufs:" key then false
  else
    let ql = String.lowercase_ascii question and ks = String.lowercase_ascii key in
    let n = String.length ql in
    let is_sep c = not ((c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-' || c = '_') in
    let rec go i =
      if i + kl > n then false
      else if String.sub ql i kl = ks
              && (i = 0 || is_sep ql.[i - 1])
              && (i + kl = n || is_sep ql.[i + kl]) then true
      else go (i + 1)
    in
    go 0

let rec collect_json buf = function
  | JString s -> Buffer.add_char buf ' '; Buffer.add_string buf s
  | JInt n -> Buffer.add_char buf ' '; Buffer.add_string buf (Int64.to_string n)
  | JFloat f -> Buffer.add_char buf ' '; Buffer.add_string buf (Printf.sprintf "%g" f)
  | JBool b -> Buffer.add_char buf ' '; Buffer.add_string buf (if b then "true" else "false")
  | JNull -> () | JArray xs -> List.iter (collect_json buf) xs
  | JObject fs ->
      List.iter (fun (k, v) ->
        if k <> "title" && k <> "name" && k <> "text" && k <> "body" && k <> "content" && k <> "summary" then
          (Buffer.add_char buf ' '; Buffer.add_string buf k; Buffer.add_char buf ':');
        collect_json buf v) fs

let row_plain_text (r : Reconstruct.rel_row) =
  let b = Buffer.create 160 in
  let add_key_if_missing s =
    if r.key <> "" && String.length r.key <= 48 && not (String.starts_with ~prefix:r.key s)
       && not (String.contains r.key '#') && not (String.starts_with ~prefix:"ufs:" r.key) then
      (Buffer.add_string b r.key; Buffer.add_string b " ")
  in
  (match Json_parser.parse r.payload with
  | Ok (JObject fs) -> (
      match (List.assoc_opt "title" fs, List.assoc_opt "text" fs) with
      | Some (JString t), Some (JString body) ->
          add_key_if_missing t;
          if String.starts_with ~prefix:t body then Buffer.add_string b body
          else (Buffer.add_string b t; Buffer.add_string b ": "; Buffer.add_string b body)
      | _, Some (JString body) -> add_key_if_missing body; Buffer.add_string b body
      | _ -> Buffer.add_string b r.key; Buffer.add_string b ": "; collect_json b (JObject fs))
  | Ok j -> Buffer.add_string b r.key; Buffer.add_string b ": "; collect_json b j
  | Error _ -> Buffer.add_string b r.key; Buffer.add_string b ": "; Buffer.add_string b r.payload);
  Semantic_bm25.clean_prose (Buffer.contents b)

let clean_span raw =
  let s = Semantic_bm25.normalize_ws raw in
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
  let push (r, via) =
    let id = (r.Reconstruct.entity_type, r.key) in
    if List.length !out < limit && not (Hashtbl.mem seen id) then (Hashtbl.add seen id (); out := (r, via) :: !out)
  in
  List.iter push xs; List.iter push ys; List.rev !out

let tokenize_lower s =
  let buf = Buffer.create 32 and out = ref [] in
  let flush () =
    if Buffer.length buf >= 3 then out := Buffer.contents buf :: !out;
    Buffer.clear buf
  in
  String.iter (fun c ->
    let lc = Char.lowercase_ascii c in
    if (lc >= 'a' && lc <= 'z') || (lc >= '0' && lc <= '9') then Buffer.add_char buf lc
    else flush ()) s;
  flush ();
  !out

let stored_neighbors ?question ~widx ~limit (r : Reconstruct.rel_row) =
  let raw_limit = max 96 (limit * 8) in
  let exp = Walk_index.expand ~direction:Graph_walk.Both ~limit:raw_limit ~include_payload:false widx ~start_type:r.entity_type ~start_key:r.key ~max_depth:1 in
  let seen = Hashtbl.create 16 in
  let all =
    List.filter_map (fun (e : Reconstruct.graph_edge) ->
      let nt, nk, dir_label =
        if e.src_type = r.entity_type && e.src_key = r.key then (e.dst_type, e.dst_key, e.edge_kind)
        else if e.dst_type = r.entity_type && e.dst_key = r.key then (e.src_type, e.src_key, e.edge_kind)
        else ("", "", "")
      in
      if nk = "" || (nt = r.entity_type && nk = r.key) || Hashtbl.mem seen (nt, nk) then None
      else (
        Hashtbl.add seen (nt, nk) ();
        let via =
          if is_obligation_edge e.edge_kind then "motif:" ^ e.edge_kind
          else if e.edge_kind = "next_section" then "next_section"
          else "stored_edge"
        in
        Option.map (fun nb -> (nb, via, Some dir_label)) (Walk_index.find_row widx ~entity_type:nt ~key:nk))) exp.edges
  in
  let ranked =
    match question with
    | None -> all
    | Some q ->
        let qtoks = tokenize_lower q in
        if qtoks = [] || List.length all <= limit then all
        else
          let sums = Walk_index.summarize_rows ~include_payload:false widx (List.map (fun (nb, _, _) -> nb) all) in
          let deg_tbl = Hashtbl.create 32 in
          List.iter (fun (ns : Graph_walk.node_summary) -> Hashtbl.replace deg_tbl (ns.entity_type, ns.key) ns.in_degree) sums;
          let score_nb (nb, via, eko) =
            let oblig_bonus =
              if is_motif_via via then 100
              else if eko = Some "implements" then 24
              else if via = "next_section" then -2
              else 0
            in
            let hay = String.lowercase_ascii (nb.Reconstruct.key ^ " " ^ row_plain_text nb) in
            let hits = List.fold_left (fun acc tok ->
              if String.length tok >= 3 then
                let n = String.length hay and tl = String.length tok in
                let rec has i = if i + tl > n then false else if String.sub hay i tl = tok then true else has (i + 1) in
                if has 0 then acc + 1 else acc
              else acc) 0 qtoks
            in
            let key_hit = key_in_question ~question:q nb.key in
            let in_deg = Option.value ~default:0 (Hashtbl.find_opt deg_tbl (nb.entity_type, nb.key)) in
            (* Dampen ubiquitous utility hubs (e.g. http_json, fault, common) unless named in question *)
            let hub_penalty = if key_hit || is_motif_via via then 0 else if in_deg >= 35 then -14 else if in_deg >= 20 then -8 else 0 in
            oblig_bonus + (hits * 5) + (if key_hit then 24 else 0) + hub_penalty
          in
          List.map (fun x -> (score_nb x, x)) all
          |> List.sort (fun (a, _) (b, _) -> compare b a)
          |> List.map snd
  in
  List.filteri (fun i _ -> i < limit) ranked

let human_edge s = String.map (function '_' | '-' -> ' ' | c -> c) s

let edge_prompt_text ~anchor_key ?edge_kind (rc : Reconstruct.rel_row) via =
  let body = row_plain_text rc in
  match edge_kind with
  | Some ek when ek <> "" && ek <> "next_section" ->
      Printf.sprintf "Relation: %s %s %s. %s" anchor_key (human_edge ek) rc.key body
  | _ ->
      if is_motif_via via then
        let ek = String.sub via 6 (String.length via - 6) in
        Printf.sprintf "Relation: %s %s %s. %s" anchor_key (human_edge ek) rc.key body
      else if via = "stored_edge" then Printf.sprintf "Related to %s: %s" anchor_key body
      else body

let format_chain_evidence ~root steps =
  let trunc = Semantic_bm25.utf8_trunc in
  match steps with
  | [] -> trunc 440 (row_plain_text root)
  | [ (ak1, ek1, r2, v2) ] ->
      trunc 170 (row_plain_text root) ^ " | "
      ^ trunc 195 (edge_prompt_text ~anchor_key:ak1 ?edge_kind:ek1 r2 v2)
  | [ (ak1, ek1, r2, v2); (ak2, ek2, r3, v3) ] ->
      trunc 105 (row_plain_text root) ^ " | "
      ^ trunc 120 (edge_prompt_text ~anchor_key:ak1 ?edge_kind:ek1 r2 v2) ^ " | "
      ^ trunc 145 (edge_prompt_text ~anchor_key:ak2 ?edge_kind:ek2 r3 v3)
  | _ -> (
      match List.rev steps with
      | [] -> trunc 440 (row_plain_text root)
      | (ak_last, ek_last, r_last, v_last) :: rev_prefix ->
          let prefix = List.rev rev_prefix in
          let edge_lbl eko via =
            match eko with
            | Some ek when ek <> "" && ek <> "next_section" -> human_edge ek
            | _ ->
                if is_motif_via via then human_edge (String.sub via 6 (String.length via - 6))
                else "linked to"
          in
          let path_s =
            String.concat "; "
              (List.map (fun (sk, eko, (dr : Reconstruct.rel_row), via) ->
                Printf.sprintf "%s %s %s" sk (edge_lbl eko via) dr.key) prefix)
          in
          trunc 200 ("Path: " ^ path_s ^ ".") ^ " | "
          ^ trunc 210 (edge_prompt_text ~anchor_key:ak_last ?edge_kind:ek_last r_last v_last))

let format_merged_evidence ~prior_wits ~root steps =
  let trunc = Semantic_bm25.utf8_trunc in
  let prior_leaves =
    prior_wits
    |> List.filter (fun (r : Reconstruct.rel_row) -> r.key <> root.Reconstruct.key)
    |> List.filteri (fun i _ -> i < 2)
  in
  if prior_leaves = [] then format_chain_evidence ~root steps
  else
    let prior_s = String.concat " | " (List.map (fun r -> trunc 130 (row_plain_text r)) prior_leaves) in
    let tail_s =
      match List.rev steps with
      | (ak, ek, rl, via) :: _ -> trunc 150 (edge_prompt_text ~anchor_key:ak ?edge_kind:ek rl via)
      | [] -> ""
    in
    if tail_s = "" then trunc 130 (row_plain_text root) ^ " | " ^ prior_s
    else trunc 110 (row_plain_text root) ^ " | " ^ prior_s ^ " | " ^ tail_s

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

let dedup_rows rows =
  let seen = Hashtbl.create 16 in
  List.filter (fun (r : Reconstruct.rel_row) ->
    let id = (r.entity_type, r.key) in if Hashtbl.mem seen id then false else (Hashtbl.add seen id (); true)) rows

let resolve_answer ~ep ~keys_only ~question ~r0 ~p0 ~p1_win ~cert_walk ~hop1_trace ~hops_all ~best_rows =
  let ( let* ) = Result.bind and trunc = Semantic_bm25.utf8_trunc in
  if keys_only then Ok ("<KEYS_ONLY>", cert_walk, 0.0, best_rows, hops_all, cert_walk)
  else
    let* sp_win, win_rows, hops_used, certainty =
      match best_rows with
      | [ ra; rb ] when cert_walk >= 0.75 ->
          let* sp2 = Orn_client.extract_span ep ~question ~passage:(trunc 300 (row_plain_text ra) ^ " | " ^ trunc 300 (row_plain_text rb)) in Ok (sp2, [ ra; rb ], hops_all, cert_walk)
      | [ ra; rb ] ->
          let* sp1 = Orn_client.extract_span ep ~question ~passage:(trunc 500 (row_plain_text r0)) in
          let* sp2 = Orn_client.extract_span ep ~question ~passage:(trunc 300 (row_plain_text ra) ^ " | " ^ trunc 300 (row_plain_text rb)) in
          if (sp1.answerable_prob >= 0.78 && sp1.span_conf >= sp2.span_conf *. 1.10 && p1_win >= 0.60) || (sp1.answerable_prob >= 0.80 && cert_walk < 0.65)
          then Ok (sp1, [ r0 ], [ hop1_trace ], min 0.99 (max p0 (0.5 *. sp1.answerable_prob +. 0.5 *. p0)))
          else Ok (sp2, [ ra; rb ], hops_all, cert_walk)
      | _ :: _ :: _ as rs ->
          let* sp = Orn_client.extract_span ep ~question ~passage:(String.concat " | " (List.map (fun r -> trunc 200 (row_plain_text r)) rs)) in Ok (sp, rs, hops_all, cert_walk)
      | _ -> let* sp1 = Orn_client.extract_span ep ~question ~passage:(trunc 500 (row_plain_text r0)) in Ok (sp1, [ r0 ], [ hop1_trace ], cert_walk)
    in
    let eff_cert = if sp_win.answerable_prob >= 0.85 && certainty >= 0.30 then max certainty 0.45 else if List.length win_rows = 1 && sp_win.answerable_prob >= 0.55 && p0 >= 0.30 then max certainty 0.43 else certainty in
    let ans = if eff_cert >= 0.42 && sp_win.span <> "" && sp_win.answerable_prob >= 0.35 then clean_span sp_win.span else "<ABSTAIN>" in
    Ok (ans, sp_win.answerable_prob, sp_win.span_conf, win_rows, hops_used, eff_cert)

let hybrid_candidates ?exclude ?(vec_reserve = 1) ~k ~bm25_hits ~rows ~vecs_opt ~qvec_opt ~vmodel_opt () =
  let tbl : (string * string, float * Reconstruct.rel_row * string) Hashtbl.t = Hashtbl.create 32 in
  let add r add_sc tag =
    let id = (r.Reconstruct.entity_type, r.key) in
    if exclude <> Some id then
      match Hashtbl.find_opt tbl id with
      | None -> Hashtbl.replace tbl id (add_sc, r, tag)
      | Some (sc, _, prev) -> Hashtbl.replace tbl id (sc +. add_sc, r, (if prev = tag then tag else "hybrid"))
  in
  List.iteri (fun idx (r, _) -> add r (1.0 /. float_of_int (61 + idx)) "bm25") bm25_hits;
  let vec_hits = match (vecs_opt, qvec_opt, vmodel_opt) with
    | Some vecs, Some qv, Some mid ->
        (match Vector_index.search_rows vecs ~model_id:mid ~query_vector:qv ~k:(max 6 k) rows with
        | Ok sr -> List.filter (fun (h : Vector_index.scored_row) -> exclude <> Some (h.row.entity_type, h.row.key)) sr.hits
        | Error _ -> [])
    | _ -> []
  in
  List.iteri (fun idx (h : Vector_index.scored_row) -> add h.row (0.65 /. float_of_int (61 + idx)) "vector") vec_hits;
  let ranked = Hashtbl.fold (fun _ v acc -> v :: acc) tbl [] |> List.sort (fun (a, _, _) (b, _, _) -> Float.compare b a) |> List.map (fun (_, r, via) -> (r, via)) in
  let vr = if vec_hits <> [] && k >= 4 then min vec_reserve 2 else 0 in
  let head = List.filteri (fun i _ -> i < k - vr) ranked in
  let vec_only = List.map (fun (h : Vector_index.scored_row) -> (h.row, "vector")) vec_hits in
  let out = merge_unique ~limit:k (merge_unique ~limit:k head (List.filteri (fun i _ -> i < vr) (List.filter (fun ((r : Reconstruct.rel_row), _) -> not (List.exists (fun ((hr : Reconstruct.rel_row), _) -> (hr.entity_type, hr.key) = (r.entity_type, r.key)) head)) vec_only))) ranked in
  if out <> [] then out else List.filter (fun (r : Reconstruct.rel_row) -> exclude <> Some (r.entity_type, r.key)) rows |> List.filteri (fun i _ -> i < k) |> List.map (fun r -> (r, "scan"))
