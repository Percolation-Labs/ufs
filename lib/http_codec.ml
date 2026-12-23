(* JSON domain codecs: frames, rows, edges, snapshots and checkpoints. *)

open Http_json

let opt_int64 = function None -> JNull | Some n -> JInt n

let ref_edge_to_json (e : Frame.ref_edge) =
  JObject
    [
      ("edge_kind", JString e.edge_kind);
      ("target_stream", JString e.target_stream);
      ("target_type", JString e.target_type);
      ("target_key", JString e.target_key);
      ("target_rev", opt_int64 e.target_rev);
    ]

let kind_fields = function
  | Frame.Live -> [ ("kind", JString "live") ]
  | Frame.Tombstone -> [ ("kind", JString "tombstone") ]
  | Frame.Retract target_lsn ->
      [ ("kind", JString "retract"); ("retract_lsn", JInt target_lsn) ]
  | Frame.Omitted { size; digest_hex; reason } ->
      [
        ("kind", JString "omitted");
        ( "omitted",
          JObject
            [
              ("size", JInt (Int64.of_int size));
              ("digest_hex", JString digest_hex);
              ("reason", JString reason);
            ] );
      ]

let cursor_to_json (c : Frame.cursor) =
  JObject
    [
      ("lineage", JString c.lineage);
      ("stream", JString c.stream);
      ("epoch", JInt c.epoch);
      ("lsn", JInt c.lsn);
    ]

let provenance_fields ~schema ~author ~basis =
  [
    ("schema", JString schema);
    ("author", JString author);
    ("basis", JArray (List.map cursor_to_json basis));
  ]

let frame_fields (f : Frame.t) =
  [
    ("lineage", JString f.lineage);
    ("stream", JString f.stream);
    ("epoch", JInt f.epoch);
    ("lsn", JInt f.lsn);
    ("request_id", JString f.request_id);
    ("prev_key_lsn", opt_int64 f.prev_key_lsn);
    ("rev", JInt f.rev);
    ("commit_ts_ms", JInt f.commit_ts_ms);
    ("valid_from_ms", JInt f.valid_from_ms);
    ("valid_to_ms", opt_int64 f.valid_to_ms);
    ("entity_type", JString f.entity_type);
    ("key", JString f.key);
  ]
  @ kind_fields f.kind
  @ provenance_fields ~schema:f.schema ~author:f.author ~basis:f.basis
  @ [
      ("format", JInt (match f.format with Frame.Legacy_v1 -> 1L | Frame.Current -> 2L));
      ("refs", JArray (List.map ref_edge_to_json f.refs));
      ("payload", JString f.payload);
      ("header_crc", JString (Printf.sprintf "%08lx" f.header_crc));
      ("payload_crc", JString (Printf.sprintf "%08lx" f.payload_crc));
      ("prev_frame_crc", JString (Printf.sprintf "%08lx" f.prev_frame_crc));
      ("chain_crc", JString (Printf.sprintf "%08lx" f.chain_crc));
    ]

let frame_to_json f = JObject (frame_fields f)

let rel_row_to_json (r : Reconstruct.rel_row) =
  JObject
    ([
       ("stream", JString r.stream);
       ("entity_type", JString r.entity_type);
       ("key", JString r.key);
       ("epoch", JInt r.epoch);
       ("rev", JInt r.rev);
       ("lsn", JInt r.lsn);
       ("valid_from_ms", JInt r.valid_from_ms);
       ("valid_to_ms", opt_int64 r.valid_to_ms);
     ]
    @ kind_fields r.kind
    @ provenance_fields ~schema:r.schema ~author:r.author ~basis:r.basis
    @ [
        ("payload", JString r.payload);
        ("refs", JArray (List.map ref_edge_to_json r.refs));
      ])

let graph_edge_to_json (e : Reconstruct.graph_edge) =
  JObject
    [
      ("src_stream", JString e.src_stream);
      ("src_type", JString e.src_type);
      ("src_key", JString e.src_key);
      ("src_rev", JInt e.src_rev);
      ("edge_kind", JString e.edge_kind);
      ("dst_stream", JString e.dst_stream);
      ("dst_type", JString e.dst_type);
      ("dst_key", JString e.dst_key);
      ("dst_rev", opt_int64 e.dst_rev);
    ]

let ref_observation_to_json (obs : Reconstruct.ref_observation) =
  let status_fields =
    match obs.status with
    | Reconstruct.Changed { cited_rev; current_rev } ->
        [
          ("status", JString "changed");
          ("cited_rev", JInt cited_rev);
          ("current_rev", JInt current_rev);
        ]
    | Reconstruct.Retracted { cited_lsn } ->
        [ ("status", JString "retracted"); ("cited_lsn", JInt cited_lsn) ]
    | Reconstruct.Unavailable -> [ ("status", JString "unavailable") ]
    | Reconstruct.Outside_coverage -> [ ("status", JString "outside_coverage") ]
  in
  JObject
    ([
       ("source_stream", JString obs.source_stream);
       ("source_type", JString obs.source_type);
       ("source_key", JString obs.source_key);
       ("source_rev", JInt obs.source_rev);
       ("edge_kind", JString obs.edge_kind);
       ("target_stream", JString obs.target_stream);
       ("target_type", JString obs.target_type);
       ("target_key", JString obs.target_key);
     ]
    @ status_fields)

let snapshot_to_json (s : Reconstruct.snapshot) =
  JObject
    [
      ("lineage", JString s.lineage);
      ("stream", JString s.stream);
      ("projector_version", JString s.projector_version);
      ("known_at", JInt s.known_at);
      ("valid_at", JInt s.valid_at);
      ("canonical_hash", JString s.canonical_hash);
      ("rows", JArray (List.map rel_row_to_json s.rows));
      ("edges", JArray (List.map graph_edge_to_json s.edges));
      ("ref_observations", JArray (List.map ref_observation_to_json s.ref_observations));
    ]

let checkpoint_to_json (c : Checkpoint.checkpoint) =
  let valid_j = match c.valid_at with None -> JNull | Some v -> JInt v in
  let pol_s =
    match c.retraction_policy with
    | Reconstruct.Reappear_earlier -> "reappear_earlier"
    | Reconstruct.Suppress -> "suppress"
  in
  JObject
    [
      ("lineage", JString c.lineage);
      ("stream", JString c.stream);
      ("cursor_lsn", JInt c.cursor_lsn);
      ("projector_version", JString c.projector_version);
      ("valid_at", valid_j);
      ("retraction_policy", JString pol_s);
      ("canonical_hash", JString c.canonical_hash);
      ("row_count", JInt (Int64.of_int (List.length c.rows)));
    ]

let node_summary_fields (n : Graph_walk.node_summary) =
  let payload_f = match n.payload with None -> [] | Some p -> [ ("payload", JString p) ] in
  [
    ("stream", JString n.stream); ("entity_type", JString n.entity_type); ("key", JString n.key);
    ("rev", JInt n.rev); ("lsn", JInt n.lsn); ("valid_from_ms", JInt n.valid_from_ms);
    ("valid_to_ms", opt_int64 n.valid_to_ms); ("schema", JString n.schema); ("author", JString n.author);
    ("out_degree", JInt (Int64.of_int n.out_degree)); ("in_degree", JInt (Int64.of_int n.in_degree));
    ("payload_preview", JString n.payload_preview);
  ] @ payload_f

let node_summary_to_json n = JObject (node_summary_fields n)

let space_stats_to_json (s : Vector_index.space_stats) =
  JObject
    [
      ("model_id", JString s.model_id); ("dims", JInt (Int64.of_int s.dims));
      ("entry_count", JInt (Int64.of_int s.entry_count));
      ("indexed_up_to_lsn", JInt s.indexed_up_to_lsn);
      ("binary_bytes_per_vec", JInt (Int64.of_int s.binary_bytes_per_vec));
    ]
