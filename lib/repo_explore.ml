(* Coding-agent repository explorer over Recollect's CSR Walk_index and Semantic_ask. *)

open Http_json
include Repo_explore_types

let ( let* ) = Result.bind

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr k j = match jfield k j with Some (JString s) -> s | _ -> ""
let jint k j = match jfield k j with Some (JInt n) -> Int64.to_int n | _ -> 0
let jstr_list k j =
  match jfield k j with
  | Some (JArray xs) -> List.filter_map (function JString s -> Some s | _ -> None) xs
  | _ -> []

let parse_payload (r : Reconstruct.rel_row) =
  match Json_parser.parse r.payload with Ok j -> j | Error _ -> JObject []

let short_summary (r : Reconstruct.rel_row) =
  let j = parse_payload r in
  let p = jstr "purpose" j in
  let raw = if p <> "" then p else let t = jstr "text" j in if t <> "" then t else Semantic_motifs.row_plain_text r in
  Semantic_bm25.utf8_trunc 108 (Semantic_bm25.normalize_ws raw)

let get_walk store =
  let st = Disk_store.stats store in
  let c = Snapshot_cache.create ~max_entries:1 () in
  (st, (Snapshot_cache.get_walk c store ~known_at:st.committed_lsn ~valid_at:Int64.max_int
          ~retraction_policy:Reconstruct.Reappear_earlier).walk)

let resolve_key widx query =
  let q = String.trim query in
  if q = "" then Error "empty key query"
  else
    let explicit =
      match String.index_opt q ':' with
      | Some i when i > 0 && i + 1 < String.length q ->
          let t = String.sub q 0 i and k = String.sub q (i + 1) (String.length q - i - 1) in
          if Option.is_some (Walk_index.find_row widx ~entity_type:t ~key:k) then Some (t, k) else None
      | _ -> None
    in
    match explicit with
    | Some pair -> Ok pair
    | None -> (
        let pref = [ "contract"; "code"; "test"; "repo"; "bb_card"; "bb_module"; "doc"; "proposal" ] in
        match List.find_map (fun et ->
          if Option.is_some (Walk_index.find_row widx ~entity_type:et ~key:q) then Some (et, q) else None) pref with
        | Some pair -> Ok pair
        | None -> (
            let ql = String.lowercase_ascii q in
            let snap = Walk_index.snapshot widx in
            let rank (r : Reconstruct.rel_row) =
              let kl = String.lowercase_ascii r.key in
              let bl = Filename.basename kl in
              let type_bias = match r.entity_type with "contract" -> 0 | "code" -> 1 | "test" -> 2 | "bb_card" -> 3 | _ -> 4 in
              if kl = ql then Some (0, type_bias)
              else if bl = ql then Some (1, type_bias)
              else if String.ends_with ~suffix:("/" ^ ql) kl then Some (2, type_bias)
              else if String.starts_with ~prefix:ql bl then Some (3, type_bias)
              else if Repo_parse.contains_sub ~sub:ql kl then Some (4, type_bias)
              else None
            in
            let cands =
              List.filter_map (fun r -> Option.map (fun sc -> (sc, r)) (rank r)) snap.rows
              |> List.sort (fun (a, r1) (b, r2) -> match compare a b with 0 -> compare r1.Reconstruct.key r2.key | c -> c)
            in
            match cands with
            | (_, r) :: _ -> Ok (r.entity_type, r.key)
            | [] -> Error ("no node matching '" ^ q ^ "' in store")))

let repo_map store =
  let st, widx = get_walk store in
  let cat = Walk_index.catalog widx in
  let snap = Walk_index.snapshot widx in
  let repo_name =
    match Walk_index.find_row widx ~entity_type:"repo" ~key:"overview" with
    | Some r -> let n = jstr "repo" (parse_payload r) in if n <> "" then n else st.stream
    | None -> st.stream
  in
  let entity_counts =
    List.map (fun (t : Graph_walk.type_summary) -> (t.entity_type, t.count)) cat.entity_types
    |> List.sort (fun (_, a) (_, b) -> compare b a)
  in
  let edge_tbl = Hashtbl.create 16 in
  List.iter (fun (e : Graph_walk.edge_triple_summary) ->
    Hashtbl.replace edge_tbl e.edge_kind (e.count + Option.value ~default:0 (Hashtbl.find_opt edge_tbl e.edge_kind))) cat.edge_kinds;
  let edge_counts =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) edge_tbl []
    |> List.sort (fun (_, a) (_, b) -> compare b a)
  in
  let code_and_contracts =
    List.filter (fun (r : Reconstruct.rel_row) -> r.entity_type = "code" || r.entity_type = "contract") snap.rows
  in
  let hub_pool =
    if code_and_contracts <> [] then code_and_contracts
    else List.filter (fun (r : Reconstruct.rel_row) -> not (String.contains r.key '#')) snap.rows
  in
  let summaries = Walk_index.summarize_rows ~include_payload:false widx hub_pool in
  let row_tbl = Hashtbl.create (max 16 (List.length hub_pool)) in
  List.iter (fun (r : Reconstruct.rel_row) -> Hashtbl.replace row_tbl (r.entity_type, r.key) r) hub_pool;
  let to_hub (ns : Graph_walk.node_summary) =
    let sum = match Hashtbl.find_opt row_tbl (ns.entity_type, ns.key) with Some r -> short_summary r | None -> "" in
    { entity_type = ns.entity_type; key = ns.key; in_degree = ns.in_degree; out_degree = ns.out_degree; summary = sum }
  in
  let core_hubs =
    summaries
    |> List.filter (fun (ns : Graph_walk.node_summary) -> ns.in_degree > 0 && not (String.contains ns.key '#'))
    |> List.sort (fun (a : Graph_walk.node_summary) b ->
           match compare b.in_degree a.in_degree with 0 -> compare b.out_degree a.out_degree | c -> c)
    |> List.filteri (fun i _ -> i < 10)
    |> List.map to_hub
  in
  let entrypoints =
    summaries
    |> List.filter (fun (ns : Graph_walk.node_summary) -> Repo_parse.is_entrypoint_path ns.key)
    |> List.sort (fun (a : Graph_walk.node_summary) b -> compare b.out_degree a.out_degree)
    |> List.filteri (fun i _ -> i < 8)
    |> List.map to_hub
  in
  let contracts_count = List.length (List.filter (fun (r : Reconstruct.rel_row) -> r.entity_type = "contract") snap.rows) in
  let code_count = List.length (List.filter (fun (r : Reconstruct.rel_row) -> r.entity_type = "code") snap.rows) in
  let tests_count = List.length (List.filter (fun (r : Reconstruct.rel_row) -> r.entity_type = "test") snap.rows) in
  let implemented_contracts = Option.value ~default:0 (Hashtbl.find_opt edge_tbl "implements") in
  let failure_hotspots =
    code_and_contracts
    |> List.filter_map (fun (r : Reconstruct.rel_row) ->
           let errs = jstr_list "errors" (parse_payload r) in
           if errs = [] then None else Some (r.entity_type ^ ":" ^ r.key, errs))
    |> List.sort (fun (_, a) (_, b) -> compare (List.length b) (List.length a))
    |> List.filteri (fun i _ -> i < 8)
  in
  { repo_name; committed_lsn = st.committed_lsn; node_count = cat.node_count; edge_count = cat.edge_count;
    entity_counts; edge_counts; entrypoints; core_hubs; contracts_count; code_count;
    implemented_contracts; tests_count; failure_hotspots }

let search_repo ?entity_type ?(limit = 10) store ~query =
  let st, widx = get_walk store in
  let snap = Walk_index.snapshot widx in
  let rows = match entity_type with Some t -> Walk_index.rows_of_type widx t | None -> snap.rows in
  let bm25 = Semantic_bm25.create Semantic_motifs.row_plain_text (Array.of_list rows) in
  let bm_hits = Semantic_bm25.topk ~k:(limit * 2) bm25 query in
  let vecs_opt =
    let v = Vector_index.create ~path:(Filename.concat (Filename.dirname st.segment_path) "vectors.rcl") () in
    if Vector_index.spaces v = [] then None else Some v
  in
  let vmodel_opt = Option.bind vecs_opt (fun v -> match Vector_index.spaces v with s :: _ -> Some s.model_id | [] -> None) in
  let qvec_opt =
    match (vecs_opt, vmodel_opt, Orn_client.is_warm ()) with
    | Some _, Some mid, Some ep when ep.model = mid ->
        (match Orn_client.embed_batch ep [ Semantic_bm25.utf8_trunc 280 query ] with Ok ([ v ], _) -> Some v | _ -> None)
    | _ -> None
  in
  let hyb = Semantic_motifs.hybrid_candidates ~k:limit ~bm25_hits:bm_hits ~rows ~vecs_opt ~qvec_opt ~vmodel_opt () in
  let bm_score_tbl = Hashtbl.create 32 in
  List.iter (fun ((r : Reconstruct.rel_row), sc) -> Hashtbl.replace bm_score_tbl (r.entity_type, r.key) sc) bm_hits;
  let sums = Walk_index.summarize_rows ~include_payload:false widx (List.map fst hyb) in
  let deg_tbl = Hashtbl.create 16 in
  List.iter (fun (ns : Graph_walk.node_summary) -> Hashtbl.replace deg_tbl (ns.entity_type, ns.key) (ns.in_degree, ns.out_degree)) sums;
  List.mapi (fun i ((r : Reconstruct.rel_row), via) ->
    let j = parse_payload r in
    let in_degree, out_degree = Option.value ~default:(0, 0) (Hashtbl.find_opt deg_tbl (r.entity_type, r.key)) in
    let score = Option.value ~default:(1.0 /. float_of_int (i + 1)) (Hashtbl.find_opt bm_score_tbl (r.entity_type, r.key)) in
    { entity_type = r.entity_type; key = r.key; score; via; in_degree; out_degree;
      routes = jstr_list "routes" j; errors = jstr_list "errors" j; summary = short_summary r }) hyb

let parse_symbol_lines j =
  List.filter_map (fun s ->
    match String.rindex_opt s ':' with
    | Some i ->
        let sym = String.sub s 0 i and ln_s = String.sub s (i + 1) (String.length s - i - 1) in
        Option.map (fun ln -> (sym, ln)) (int_of_string_opt ln_s)
    | None -> None) (jstr_list "symbol_lines" j)

let read_source_excerpt ~widx ~path ~sym_lines ?source_range ?symbol () =
  let want = Option.is_some source_range || Option.is_some symbol in
  if not want || path = "" then []
  else
    let root =
      match Walk_index.find_row widx ~entity_type:"repo" ~key:"overview" with
      | Some ov -> jstr "root" (parse_payload ov) | None -> ""
    in
    let full_path = if root <> "" && not (Filename.is_relative path |> not) then Filename.concat root path else path in
    if not (Sys.file_exists full_path) || Sys.is_directory full_path then []
    else
      let lines = In_channel.with_open_bin full_path In_channel.input_all |> String.split_on_char '\n' |> Array.of_list in
      let total = Array.length lines in
      let start_l, end_l =
        match (symbol, source_range) with
        | Some sym, _ ->
            let sl = String.lowercase_ascii sym in
            let found_ln =
              match List.find_opt (fun (k, _) ->
                let kl = String.lowercase_ascii k in kl = sl || String.ends_with ~suffix:(" " ^ sl) kl || Repo_parse.contains_sub ~sub:sl kl) sym_lines with
              | Some (_, ln) -> Some ln
              | None ->
                  let rec scan i = if i >= total then None else if Repo_parse.contains_sub ~sub:sl (String.lowercase_ascii lines.(i)) then Some (i + 1) else scan (i + 1) in
                  scan 0
            in
            (match found_ln with Some ln -> (max 1 (ln - 2), min total (ln + 26)) | None -> (1, min total 40))
        | None, Some (a, b) -> (max 1 a, min total (min (a + 120) b))
        | None, None -> (1, 0)
      in
      let rec collect i acc =
        if i > end_l || i > total then List.rev acc
        else collect (i + 1) ((i, lines.(i - 1)) :: acc)
      in
      collect start_l []

let inspect_node ?source_range ?symbol store ~query =
  let _, widx = get_walk store in
  let* entity_type, key = resolve_key widx query in
  match Walk_index.find_row widx ~entity_type ~key with
  | None -> Error ("node not found: " ^ entity_type ^ ":" ^ key)
  | Some r ->
      let j = parse_payload r in
      let exp = Walk_index.expand ~direction:Graph_walk.Both ~limit:64 ~include_payload:false widx ~start_type:entity_type ~start_key:key ~max_depth:1 in
      let mk_link dir ek pt pk =
        let ps = match Walk_index.find_row widx ~entity_type:pt ~key:pk with Some pr -> short_summary pr | None -> "" in
        { direction = dir; edge_kind = ek; peer_type = pt; peer_key = pk; peer_summary = ps }
      in
      let outgoing = ref [] and incoming = ref [] in
      List.iter (fun (e : Reconstruct.graph_edge) ->
        if e.src_type = entity_type && e.src_key = key then
          outgoing := mk_link "out" e.edge_kind e.dst_type e.dst_key :: !outgoing
        else if e.dst_type = entity_type && e.dst_key = key then
          incoming := mk_link "in" e.edge_kind e.src_type e.src_key :: !incoming) exp.edges;
      let hist = Disk_store.history_walk store ~entity_type ~key ~limit:20 in
      let symbol_lines = parse_symbol_lines j in
      let path = let p = jstr "path" j in if p <> "" then p else key in
      let source_excerpt = read_source_excerpt ~widx ~path ~sym_lines:symbol_lines ?source_range ?symbol () in
      Ok {
        entity_type; key; rev = r.rev; lsn = r.lsn;
        title = jstr "title" j; text = jstr "text" j; lang = jstr "lang" j; lines = jint "lines" j;
        exports = jstr_list "exports" j; symbol_lines; routes = jstr_list "routes" j;
        errors = jstr_list "errors" j; deps = jstr_list "deps" j;
        test_cases = jstr_list "test_cases" j; source_excerpt;
        outgoing = List.rev !outgoing; incoming = List.rev !incoming;
        ref_observations = exp.ref_observations; history_count = List.length hist;
      }

let walk_node ?(depth = 2) ?(direction = Graph_walk.Both) ?(edge_kinds = []) ?(limit = 40) store ~query =
  let _, widx = get_walk store in
  let* entity_type, key = resolve_key widx query in
  Ok (Walk_index.expand ~direction ~edge_kinds ~limit ~include_payload:false widx ~start_type:entity_type ~start_key:key ~max_depth:depth)

let repo_brief ?url ?(hops = 4) store =
  let map = repo_map store in
  let sess = Semantic_ask.create_session store in
  let doc_sess =
    let has_docs = List.exists (fun (t, c) -> t = "doc" && c > 0) map.entity_counts in
    if has_docs then Semantic_ask.create_session ~entity_type:"doc" store else sess
  in
  let name = map.repo_name in
  let questions =
    if map.code_count > 0 || map.contracts_count > 0 then [
      ("Purpose & Architecture", doc_sess, Printf.sprintf "What is the core purpose of %s and how is its architecture organized?" name);
      ("Core Contracts & Interfaces", sess, Printf.sprintf "What are the main public interfaces, protocols, or contracts in %s?" name);
      ("Failure Modes & Invariants", sess, Printf.sprintf "What are the key failure modes, error conditions, and safety invariants enforced in %s?" name);
      ("Entrypoints & Execution", sess, Printf.sprintf "Which modules or commands serve as the primary entrypoints and execution engine in %s?" name);
    ] else [
      ("Overview & Purpose", doc_sess, Printf.sprintf "What is %s about and what are its main entities?" name);
      ("Core Rules & Policies", sess, Printf.sprintf "What are the primary rules, policies, or contracts recorded in %s?" name);
      ("Exceptions & Conflicts", sess, Printf.sprintf "What waivers, exceptions, disputes, or failure risks exist in %s?" name);
      ("Key Dependencies", sess, Printf.sprintf "What are the most important dependencies or relationships in %s?" name);
    ]
  in
  let rec run acc = function
    | [] -> Ok { map; probes = List.rev acc }
    | (topic, s, question) :: rest ->
        let* result = Semantic_ask.ask_session ?url ~keys_only:true ~max_hops:hops s ~question in
        run ({ topic; question; result } :: acc) rest
  in
  run [] questions
