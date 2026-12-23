(* HTTP handlers for iterated agent graph walking: /v1/catalog, bitemporal
   /v1/index field/keyword retrieve, and bidirectional /v1/graph expand. *)

open Http_types
open Http_json
open Http_codec
open Http_response

let ( let* ) = Result.bind

let parse_policy query =
  match Option.map String.lowercase_ascii (query_nonempty query "policy") with
  | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
  | Some "suppress" -> Ok Reconstruct.Suppress
  | Some other ->
      Error (Printf.sprintf "invalid policy '%s' (expected 'reappear' or 'suppress')" other)

let parse_bool query name =
  match Option.map String.lowercase_ascii (query_nonempty query name) with
  | Some ("true" | "1" | "yes") -> true
  | _ -> false

let parse_edge_kinds query =
  match query_nonempty query "edge_kind" with
  | None -> []
  | Some raw ->
      String.split_on_char ',' raw
      |> List.filter_map (fun s -> let t = String.trim s in if t = "" then None else Some t)

let parse_temporal store query =
  let st = Disk_store.stats store in
  let* known_opt = query_int64_opt query "known_at" in
  let* valid_opt = query_int64_opt query "valid_at" in
  let* policy = parse_policy query in
  Ok
    ( Option.value known_opt ~default:st.committed_lsn,
      Option.value valid_opt ~default:Int64.max_int,
      policy )

let build_snapshot store ~known_at ~valid_at ~retraction_policy =
  let st = Disk_store.stats store in
  Reconstruct.reconstruct_at_time ~scope:(st.lineage, st.stream) ~known_at ~valid_at
    ~retraction_policy (Disk_store.frames_at store ~valid_at)

let node_summary_to_json (n : Graph_walk.node_summary) =
  let payload_field =
    match n.payload with None -> [] | Some p -> [ ("payload", JString p) ]
  in
  JObject
    ([
       ("stream", JString n.stream);
       ("entity_type", JString n.entity_type);
       ("key", JString n.key);
       ("rev", JInt n.rev);
       ("lsn", JInt n.lsn);
       ("valid_from_ms", JInt n.valid_from_ms);
       ("valid_to_ms", (match n.valid_to_ms with None -> JNull | Some v -> JInt v));
       ("schema", JString n.schema);
       ("author", JString n.author);
       ("out_degree", JInt (Int64.of_int n.out_degree));
       ("in_degree", JInt (Int64.of_int n.in_degree));
       ("payload_preview", JString n.payload_preview);
     ]
    @ payload_field)

let handle_catalog index ?vectors store (req : request) =
  match parse_temporal store req.query with
  | Error msg -> bad_request msg
  | Ok (known_at, valid_at, retraction_policy) ->
      let snap = build_snapshot store ~known_at ~valid_at ~retraction_policy in
      let cat = Graph_walk.catalog snap in
      let idx = Secondary_index_live.index index in
      let type_j (t : Graph_walk.type_summary) =
        JObject
          [
            ("type", JString t.entity_type);
            ("count", JInt (Int64.of_int t.count));
            ("fields", JArray (List.map (fun s -> JString s) t.fields));
          ]
      in
      let edge_j (e : Graph_walk.edge_triple_summary) =
        JObject
          [
            ("src_type", JString e.src_type);
            ("edge_kind", JString e.edge_kind);
            ("dst_type", JString e.dst_type);
            ("count", JInt (Int64.of_int e.count));
          ]
      in
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("lineage", JString cat.lineage);
             ("stream", JString cat.stream);
             ("projector_version", JString cat.projector_version);
             ("known_at", JInt cat.known_at);
             ("valid_at", JInt cat.valid_at);
             ("canonical_hash", JString cat.canonical_hash);
             ("node_count", JInt (Int64.of_int cat.node_count));
             ("edge_count", JInt (Int64.of_int cat.edge_count));
             ("indexed_fields", JArray (List.map (fun s -> JString s) (Secondary_index.indexed_fields idx)));
             ( "vector_spaces",
               JArray
                 (match vectors with
                 | None -> []
                 | Some v -> List.map Http_vector.space_stats_to_json (Vector_index.spaces v)) );
             ("entity_types", JArray (List.map type_j cat.entity_types));
             ("edge_kinds", JArray (List.map edge_j cat.edge_kinds));
           ])

let is_live_indexed idx field =
  field = "entity_type" || field = "kind"
  || List.mem field (Secondary_index.indexed_fields idx)

let handle_index index store (req : request) =
  let st = Disk_store.stats store in
  let idx = Secondary_index_live.index index in
  let field_opt = query_nonempty req.query "field" in
  let value_opt = query_nonempty req.query "value" in
  let q_opt = query_nonempty req.query "q" in
  let entity_type = query_nonempty req.query "type" in
  let has_temporal =
    Option.is_some (query_nonempty req.query "known_at")
    || Option.is_some (query_nonempty req.query "valid_at")
    || Option.is_some (query_nonempty req.query "policy")
  in
  let include_payload = parse_bool req.query "include_payload" in
  match (field_opt, value_opt, q_opt) with
  | None, None, None when not has_temporal && Option.is_none entity_type ->
      let stat_rows =
        Secondary_index.stats idx
        |> List.map (fun (f, n) -> JObject [ ("field", JString f); ("entries", JInt (Int64.of_int n)) ])
      in
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("lineage", JString st.lineage);
             ("stream", JString st.stream);
             ("fields", JArray (List.map (fun s -> JString s) (Secondary_index.indexed_fields idx)));
             ("stats", JArray stat_rows);
           ])
  | Some _, None, _ | None, Some _, _ ->
      bad_request "both 'field' and 'value' must be supplied together"
  | Some field, Some value, None when (not has_temporal) && (not include_payload) && is_live_indexed idx field -> (
      match query_int_opt req.query "limit" with
      | Error msg -> bad_request msg
      | Ok limit_opt ->
          let limit = Option.value limit_opt ~default:100 in
          let frames = Secondary_index.query ?entity_type ~field ~value ~limit idx in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("lineage", JString st.lineage);
                 ("stream", JString st.stream);
                 ("field", JString field);
                 ("value", JString value);
                 ("count", JInt (Int64.of_int (List.length frames)));
                 ("frames", JArray (List.map frame_to_json frames));
               ]))
  | _ -> (
      let parsed =
        let* known_at, valid_at, policy = parse_temporal store req.query in
        let* limit_opt = query_int_opt req.query "limit" in
        Ok (known_at, valid_at, policy, Option.value limit_opt ~default:50)
      in
      match parsed with
      | Error msg -> bad_request msg
      | Ok (known_at, valid_at, retraction_policy, limit) ->
          let snap = build_snapshot store ~known_at ~valid_at ~retraction_policy in
          let res =
            Graph_walk.search ?entity_type ?field:field_opt ?value:value_opt ?query:q_opt
              ~limit ~include_payload snap
          in
          let opt_str = function None -> JNull | Some s -> JString s in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("mode", JString "bitemporal");
                 ("lineage", JString snap.lineage);
                 ("stream", JString snap.stream);
                 ("projector_version", JString snap.projector_version);
                 ("known_at", JInt known_at);
                 ("valid_at", JInt valid_at);
                 ("canonical_hash", JString snap.canonical_hash);
                 ("type", opt_str entity_type);
                 ("field", opt_str field_opt);
                 ("value", opt_str value_opt);
                 ("q", opt_str q_opt);
                 ("total_matches", JInt (Int64.of_int res.total_matches));
                 ("count", JInt (Int64.of_int (List.length res.matches)));
                 ("truncated", JBool res.truncated);
                 ("matches", JArray (List.map node_summary_to_json res.matches));
               ]))

let handle_graph store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some start_type, Some start_key -> (
      let parsed =
        let* known_at, valid_at, policy = parse_temporal store req.query in
        let* depth_opt = query_int_opt req.query "depth" in
        let* limit_opt = query_int_opt req.query "limit" in
        let* direction =
          match query_nonempty req.query "direction" with
          | None -> Ok Graph_walk.Out
          | Some d -> Graph_walk.direction_of_string d
        in
        Ok
          ( known_at,
            valid_at,
            policy,
            Option.value depth_opt ~default:3,
            limit_opt,
            direction,
            parse_edge_kinds req.query,
            parse_bool req.query "include_payload" )
      in
      match parsed with
      | Error msg -> bad_request msg
      | Ok (known_at, valid_at, retraction_policy, max_depth, limit, direction, edge_kinds, include_payload) ->
          let snap = build_snapshot store ~known_at ~valid_at ~retraction_policy in
          let res =
            Graph_walk.expand ~direction ~edge_kinds ?limit ~include_payload snap ~start_type
              ~start_key ~max_depth
          in
          let seed_json = match res.seed with None -> JNull | Some n -> node_summary_to_json n in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("lineage", JString snap.lineage);
                 ("projector_version", JString snap.projector_version);
                 ("known_at", JInt known_at);
                 ("valid_at", JInt valid_at);
                 ("canonical_hash", JString snap.canonical_hash);
                 ("start_type", JString start_type);
                 ("start_key", JString start_key);
                 ("found", JBool res.found);
                 ("seed", seed_json);
                 ("direction", JString (Graph_walk.direction_to_string res.direction));
                 ("edge_kinds", JArray (List.map (fun s -> JString s) res.edge_kinds));
                 ("max_depth", JInt (Int64.of_int res.max_depth));
                 ("truncated", JBool res.truncated);
                 ("node_count", JInt (Int64.of_int (List.length res.nodes)));
                 ("nodes", JArray (List.map node_summary_to_json res.nodes));
                 ("edge_count", JInt (Int64.of_int (List.length res.edges)));
                 ("edges", JArray (List.map graph_edge_to_json res.edges));
                 ("ref_observations", JArray (List.map ref_observation_to_json res.ref_observations));
               ]))
  | _ -> bad_request "query parameters 'type' and 'key' are required"
