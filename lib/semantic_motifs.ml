(* Structural graph-motif helpers, obligation-edge detection, edge-annotated
   candidate formatting, and BM25 + RaBitQ hybrid RRF candidate fusion. *)

open Http_json

let is_obligation_edge k =
  match String.lowercase_ascii k with
  | "unless" | "overrides" | "refutes" | "contradicts" | "verifies" | "requires" | "blocked_by" | "supersedes" -> true
  | _ -> false

let is_motif_via via = String.starts_with ~prefix:"motif:" via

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

let stored_neighbors ~widx ~limit (r : Reconstruct.rel_row) =
  let exp = Walk_index.expand ~direction:Graph_walk.Both ~limit ~include_payload:false widx ~start_type:r.entity_type ~start_key:r.key ~max_depth:1 in
  let seen = Hashtbl.create 8 in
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
