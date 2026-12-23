(* HTTP handlers for off-Raft vector predicates: /v1/vectors, /v1/index/search,
   and /v1/graph/expand. Pure OCaml stdlib, zero external dependencies. *)

open Http_types
open Http_json
open Http_codec
open Http_response

let ( let* ) = Result.bind
let ( and* ) a b = match (a, b) with Ok x, Ok y -> Ok (x, y) | Error e, _ | _, Error e -> Error e

let jfield k = function JObject fs -> List.assoc_opt k fs | _ -> None
let jstr_opt k j = match jfield k j with Some (JString s) when String.trim s <> "" -> Some (String.trim s) | _ -> None
let jbool_opt k j = match jfield k j with Some (JBool b) -> Some b | _ -> None

let jint64_opt k j =
  match jfield k j with None | Some JNull -> Ok None | Some (JInt n) -> Ok (Some n) | _ -> Error ("field '" ^ k ^ "' must be int")

let jint_opt k j = Result.map (Option.map Int64.to_int) (jint64_opt k j)
let req_str k j = match jstr_opt k j with Some s -> Ok s | None -> Error ("missing '" ^ k ^ "'")
let req_int64 k j = match jint64_opt k j with Ok (Some v) -> Ok v | Ok None -> Error ("missing '" ^ k ^ "'") | Error e -> Error e
let req_int k j = match jint_opt k j with Ok (Some v) -> Ok v | Ok None -> Error ("missing '" ^ k ^ "'") | Error e -> Error e

let parse_float_array k j =
  match jfield k j with
  | None | Some JNull -> Ok None
  | Some (JArray xs) ->
      let rec loop acc = function
        | [] -> Ok (Some (Array.of_list (List.rev acc)))
        | JFloat f :: rest -> loop (f :: acc) rest
        | JInt n :: rest -> loop (Int64.to_float n :: acc) rest
        | _ -> Error (Printf.sprintf "field '%s' must be an array of numbers" k)
      in
      loop [] xs
  | _ -> Error (Printf.sprintf "field '%s' must be an array of numbers" k)

let parse_string_list k j =
  match jfield k j with
  | None | Some JNull -> Ok []
  | Some (JArray xs) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | JString s :: rest -> let t = String.trim s in loop (if t = "" then acc else t :: acc) rest
        | _ -> Error (Printf.sprintf "field '%s' must be an array of strings" k)
      in
      loop [] xs
  | _ -> Error (Printf.sprintf "field '%s' must be an array of strings" k)

let parse_policy_opt j =
  match Option.map String.lowercase_ascii (jstr_opt "policy" j) with
  | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
  | Some "suppress" -> Ok Reconstruct.Suppress
  | Some other -> Error (Printf.sprintf "invalid policy '%s'" other)

let space_stats_to_json (s : Vector_index.space_stats) =
  JObject
    [
      ("model_id", JString s.model_id); ("dims", JInt (Int64.of_int s.dims));
      ("entry_count", JInt (Int64.of_int s.entry_count));
      ("indexed_up_to_lsn", JInt s.indexed_up_to_lsn);
      ("binary_bytes_per_vec", JInt (Int64.of_int s.binary_bytes_per_vec));
    ]

let node_summary_fields (n : Graph_walk.node_summary) =
  let payload_f = match n.payload with None -> [] | Some p -> [ ("payload", JString p) ] in
  [
    ("stream", JString n.stream); ("entity_type", JString n.entity_type); ("key", JString n.key);
    ("rev", JInt n.rev); ("lsn", JInt n.lsn); ("valid_from_ms", JInt n.valid_from_ms);
    ("valid_to_ms", (match n.valid_to_ms with None -> JNull | Some v -> JInt v));
    ("schema", JString n.schema); ("author", JString n.author);
    ("out_degree", JInt (Int64.of_int n.out_degree)); ("in_degree", JInt (Int64.of_int n.in_degree));
    ("payload_preview", JString n.payload_preview);
  ] @ payload_f

let handle_vectors_list vectors store =
  let st = Disk_store.stats store in
  json_response ~status:200 ~reason:"OK"
    (JObject
       [
         ("lineage", JString st.lineage); ("stream", JString st.stream);
         ("committed_lsn", JInt st.committed_lsn);
         ("spaces", JArray (List.map space_stats_to_json (Vector_index.spaces vectors)));
       ])

let handle_vectors_upsert vectors store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* body = Json_parser.parse req.body in
    let* model_id = req_str "model_id" body in
    let* dims = req_int "dims" body in
    let* cursor = jint64_opt "indexed_up_to_lsn" body in
    let* raw_entries =
      match jfield "entries" body with Some (JArray xs) -> Ok xs | None | Some JNull -> Ok [] | _ -> Error "'entries' must be an array"
    in
    let rec parse_entries acc = function
      | [] -> Ok (List.rev acc)
      | item :: rest ->
          let* entity_type = req_str "entity_type" item and* key = req_str "key" item in
          let* rev = req_int64 "rev" item and* lsn = req_int64 "lsn" item in
          let field = Option.value (jstr_opt "field" item) ~default:"payload" in
          let stream = Option.value (jstr_opt "stream" item) ~default:st.stream in
          let* vector = match parse_float_array "vector" item with Ok (Some v) -> Ok v | Ok None -> Error "entry missing 'vector'" | Error e -> Error e in
          parse_entries ({ Vector_index.stream; entity_type; key; rev; lsn; field; vector } :: acc) rest
    in
    let* entries = parse_entries [] raw_entries in
    let* stats = Vector_index.upsert_batch vectors ~model_id ~dims ?indexed_up_to_lsn:cursor entries in
    Ok (List.length entries, stats)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (indexed, stats) ->
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("model_id", JString stats.model_id); ("dims", JInt (Int64.of_int stats.dims));
             ("indexed", JInt (Int64.of_int indexed)); ("entry_count", JInt (Int64.of_int stats.entry_count));
             ("indexed_up_to_lsn", JInt stats.indexed_up_to_lsn);
             ("binary_bytes_per_vec", JInt (Int64.of_int stats.binary_bytes_per_vec));
           ])

let row_matches_prefilter ~entity_type ~field ~value (r : Reconstruct.rel_row) =
  (match entity_type with None -> true | Some t -> r.entity_type = t)
  && match (field, value) with
     | Some f, Some v -> (
         match f with
         | "entity_type" -> r.entity_type = v | "key" -> r.key = v | "author" -> r.author = v | "schema" -> r.schema = v
         | _ -> List.exists (fun (k, vl) -> k = f && vl = v) (Secondary_index.extract_payload_fields r.payload))
     | _ -> true

let build_summary_table ~include_payload (snap : Reconstruct.snapshot) =
  let res = Graph_walk.search ~limit:(max 1 (List.length snap.rows)) ~include_payload snap in
  let tbl = Hashtbl.create (max 16 (List.length res.matches)) in
  List.iter (fun (n : Graph_walk.node_summary) -> Hashtbl.replace tbl (n.entity_type, n.key) n) res.matches;
  tbl

let rec take n acc = function _ when n <= 0 -> List.rev acc | [] -> List.rev acc | x :: xs -> take (n - 1) (x :: acc) xs

let fuse_rrf ~sum_tbl ~kw_matches ~vec_hits ~k =
  let tbl : (string * string, float * Graph_walk.node_summary * float option * string option) Hashtbl.t = Hashtbl.create 32 in
  List.iteri
    (fun idx (h : Vector_index.scored_row) ->
      let id = (h.row.entity_type, h.row.key) in
      Option.iter (fun ns -> Hashtbl.replace tbl id (1.0 /. float_of_int (61 + idx), ns, Some h.score, Some h.matched_field))
        (Hashtbl.find_opt sum_tbl id))
    vec_hits;
  List.iteri
    (fun idx (ns : Graph_walk.node_summary) ->
      let id = (ns.entity_type, ns.key) and add = 1.0 /. float_of_int (61 + idx) in
      match Hashtbl.find_opt tbl id with
      | None -> Hashtbl.replace tbl id (add, ns, None, None)
      | Some (cur, _, vs, mf) -> Hashtbl.replace tbl id (cur +. add, ns, vs, mf))
    kw_matches;
  Hashtbl.fold (fun _ v acc -> v :: acc) tbl []
  |> List.sort (fun (s1, (n1 : Graph_walk.node_summary), _, _) (s2, n2, _, _) ->
         match Float.compare s2 s1 with 0 -> compare (n1.entity_type, n1.key) (n2.entity_type, n2.key) | c -> c)
  |> take k []
  |> List.map (fun (rrf, ns, vs, mf) ->
         let extra =
           [ ("score", JFloat rrf) ]
           @ (match vs with None -> [] | Some v -> [ ("vector_score", JFloat v) ])
           @ (match mf with None -> [] | Some f -> [ ("matched_field", JString f) ])
         in
         JObject (node_summary_fields ns @ extra))

let handle_index_search vectors store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* body = Json_parser.parse req.body in
    let* known_opt = jint64_opt "known_at" body in
    let* valid_opt = jint64_opt "valid_at" body in
    let* policy = parse_policy_opt body in
    let* k_opt = jint_opt "k" body in
    let* lim_opt = jint_opt "limit" body in
    let* vec_opt = parse_float_array "vector" body in
    let entity_type = jstr_opt "entity_type" body and field = jstr_opt "field" body and value = jstr_opt "value" body in
    let* () = match (field, value) with Some _, None | None, Some _ -> Error "'field' and 'value' must be supplied together" | _ -> Ok () in
    let q = jstr_opt "q" body and model_id = jstr_opt "model_id" body and vector_field = jstr_opt "vector_field" body in
    let* () = match (vec_opt, model_id) with Some _, None -> Error "'model_id' is required when 'vector' is supplied" | _ -> Ok () in
    let include_payload = Option.value (jbool_opt "include_payload" body) ~default:false in
    let k = max 0 (Option.value k_opt ~default:(Option.value lim_opt ~default:10)) in
    Ok (Option.value known_opt ~default:st.committed_lsn, Option.value valid_opt ~default:Int64.max_int,
        policy, entity_type, field, value, q, model_id, vec_opt, vector_field, k, include_payload)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (known_at, valid_at, policy, entity_type, field, value, q, model_id, vec_opt, vector_field, k, include_payload) -> (
      let snap =
        Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream) ~known_at ~valid_at
          ~retraction_policy:policy (Disk_store.frames_at store ~valid_at)
      in
      let prefiltered = List.filter (row_matches_prefilter ~entity_type ~field ~value) snap.rows in
      let sum_tbl = build_summary_table ~include_payload snap in
      match (vec_opt, model_id) with
      | None, _ ->
          let res = Graph_walk.search ?entity_type ?field ?value ?query:q ~limit:k ~include_payload snap in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("mode", JString "keyword"); ("lineage", JString snap.lineage); ("stream", JString snap.stream);
                 ("known_at", JInt known_at); ("valid_at", JInt valid_at); ("canonical_hash", JString snap.canonical_hash);
                 ("total_matches", JInt (Int64.of_int res.total_matches)); ("count", JInt (Int64.of_int (List.length res.matches)));
                 ("truncated", JBool res.truncated);
                 ("matches", JArray (List.map (fun n -> JObject (node_summary_fields n)) res.matches));
               ])
      | Some query_vector, Some mid -> (
          let vec_k = match q with None -> k | Some _ -> max 20 (k * 3) in
          match Vector_index.search_rows vectors ~model_id:mid ~query_vector ?vector_field ~k:vec_k prefiltered with
          | Error msg -> bad_request msg
          | Ok vres ->
              let mode, match_objs =
                match q with
                | None ->
                    let objs =
                      List.filter_map
                        (fun (h : Vector_index.scored_row) ->
                          Option.map (fun ns ->
                              JObject (node_summary_fields ns
                                       @ [ ("score", JFloat h.score); ("hamming", JInt (Int64.of_int h.hamming));
                                           ("matched_field", JString h.matched_field) ]))
                            (Hashtbl.find_opt sum_tbl (h.row.entity_type, h.row.key)))
                        vres.hits
                    in
                    ("vector", objs)
                | Some query_text ->
                    let kw = Graph_walk.search ?entity_type ?field ?value ~query:query_text ~limit:vec_k ~include_payload snap in
                    ("hybrid_rrf", fuse_rrf ~sum_tbl ~kw_matches:kw.matches ~vec_hits:vres.hits ~k)
              in
              json_response ~status:200 ~reason:"OK"
                (JObject
                   [
                     ("mode", JString mode); ("lineage", JString snap.lineage); ("stream", JString snap.stream);
                     ("known_at", JInt known_at); ("valid_at", JInt valid_at); ("canonical_hash", JString snap.canonical_hash);
                     ("model_id", JString vres.model_id); ("dims", JInt (Int64.of_int vres.dims));
                     ("indexed_up_to_lsn", JInt vres.indexed_up_to_lsn);
                     ("unindexed_tail_count", JInt (Int64.of_int vres.unindexed_tail_count));
                     ("candidates_scored", JInt (Int64.of_int vres.candidates_scored));
                     ("count", JInt (Int64.of_int (List.length match_objs)));
                     ("matches", JArray match_objs);
                   ]))
      | Some _, None -> bad_request "'model_id' is required")

let handle_graph_expand vectors store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* body = Json_parser.parse req.body in
    let* start_type = req_str "type" body in
    let* start_key = req_str "key" body in
    let* known_opt = jint64_opt "known_at" body in
    let* valid_opt = jint64_opt "valid_at" body in
    let* policy = parse_policy_opt body in
    let* depth_opt = jint_opt "depth" body in
    let* limit_opt = jint_opt "limit" body in
    let* direction = match jstr_opt "direction" body with None -> Ok Graph_walk.Both | Some d -> Graph_walk.direction_of_string d in
    let* edge_kinds = parse_string_list "edge_kinds" body in
    let* vec_opt = parse_float_array "vector" body in
    let model_id = jstr_opt "model_id" body and vector_field = jstr_opt "vector_field" body in
    let* () = match (vec_opt, model_id) with Some _, None -> Error "'model_id' is required when 'vector' is supplied" | _ -> Ok () in
    let include_payload = Option.value (jbool_opt "include_payload" body) ~default:false in
    Ok (start_type, start_key, Option.value known_opt ~default:st.committed_lsn,
        Option.value valid_opt ~default:Int64.max_int, policy, Option.value depth_opt ~default:1,
        limit_opt, direction, edge_kinds, vec_opt, model_id, vector_field, include_payload)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (start_type, start_key, known_at, valid_at, policy, max_depth, limit, direction, edge_kinds, vec_opt, model_id, vector_field, include_payload) -> (
      let snap =
        Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream) ~known_at ~valid_at
          ~retraction_policy:policy (Disk_store.frames_at store ~valid_at)
      in
      let res = Graph_walk.expand ~direction ~edge_kinds ?limit ~include_payload snap ~start_type ~start_key ~max_depth in
      let nodes_res =
        match (vec_opt, model_id) with
        | Some query_vector, Some mid -> Vector_index.rank_nodes vectors ~model_id:mid ~query_vector ?vector_field snap res.nodes
        | _ -> Ok (List.map (fun n -> (n, None, None)) res.nodes)
      in
      match nodes_res with
      | Error msg -> bad_request msg
      | Ok ranked ->
          let node_json (n, s_opt, f_opt) =
            let ex = (match s_opt with None -> [] | Some s -> [ ("score", JFloat s) ])
                     @ (match f_opt with None -> [] | Some f -> [ ("matched_field", JString f) ]) in
            JObject (node_summary_fields n @ ex)
          in
          let seed_j = match res.seed with None -> JNull | Some n -> JObject (node_summary_fields n) in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [ ("lineage", JString snap.lineage); ("known_at", JInt known_at); ("valid_at", JInt valid_at);
                 ("canonical_hash", JString snap.canonical_hash); ("start_type", JString start_type);
                 ("start_key", JString start_key); ("found", JBool res.found); ("seed", seed_j);
                 ("direction", JString (Graph_walk.direction_to_string res.direction));
                 ("max_depth", JInt (Int64.of_int res.max_depth)); ("truncated", JBool res.truncated);
                 ("node_count", JInt (Int64.of_int (List.length ranked))); ("nodes", JArray (List.map node_json ranked));
                 ("edge_count", JInt (Int64.of_int (List.length res.edges))); ("edges", JArray (List.map graph_edge_to_json res.edges));
                 ("ref_observations", JArray (List.map ref_observation_to_json res.ref_observations)) ]))
