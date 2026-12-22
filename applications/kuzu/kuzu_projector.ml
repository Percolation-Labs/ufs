(* Pure-OCaml KuzuDB temporal graph exporter (nodes CSVs with promoted typed
   p_* payload columns, multi-pair rel CSVs, ref_observations CSV,
   snapshot_meta CSV, load.cypher, and manifest.json). *)

open Recollect
open Http_json

type export_summary = {
  out_dir : string;
  lineage : string;
  stream : string;
  known_at : int64;
  valid_at : int64;
  canonical_hash : string;
  node_tables : string list;
  rel_tables : string list;
  node_count : int;
  edge_count : int;
  observation_count : int;
  cypher_path : string;
  manifest_path : string;
}

let ( let* ) = Result.bind
let sanitize_ident = Kuzu_schema.sanitize_ident

let csv_field s =
  let needs_quote =
    String.exists (function ',' | '"' | '\n' | '\r' -> true | _ -> false) s
  in
  if not needs_quote then s
  else
    let buf = Buffer.create (String.length s + 4) in
    Buffer.add_char buf '"';
    String.iter
      (fun c ->
        if c = '"' then Buffer.add_string buf "\"\"" else Buffer.add_char buf c)
      s;
    Buffer.add_char buf '"';
    Buffer.contents buf

let csv_row cols = String.concat "," (List.map csv_field cols) ^ "\n"

let write_file path content =
  try
    let oc = open_out_bin path in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc content);
    Ok ()
  with Sys_error msg -> Error msg

let kind_str = function
  | Frame.Live -> "live"
  | Frame.Tombstone -> "tombstone"
  | Frame.Retract n -> Printf.sprintf "retract:%Ld" n
  | Frame.Omitted { reason; _ } -> "omitted:" ^ reason

let obs_status_detail = function
  | Reconstruct.Changed { cited_rev; current_rev } ->
      ("changed", Printf.sprintf "cited_rev=%Ld current_rev=%Ld" cited_rev current_rev)
  | Reconstruct.Retracted { cited_lsn } ->
      ("retracted", Printf.sprintf "cited_lsn=%Ld" cited_lsn)
  | Reconstruct.Unavailable -> ("unavailable", "target not present at coordinate")
  | Reconstruct.Outside_coverage -> ("outside_coverage", "target in another stream")

let group_by key_fn items =
  let tbl = Hashtbl.create 16 in
  List.iter
    (fun x ->
      let k = key_fn x in
      Hashtbl.replace tbl k (x :: Option.value (Hashtbl.find_opt tbl k) ~default:[]))
    items;
  Hashtbl.fold (fun k vs acc -> (k, List.rev vs) :: acc) tbl []
  |> List.sort (fun (a, _) (b, _) -> compare a b)

let write_nodes ~out_dir (rows : Reconstruct.rel_row list) =
  let by_type = group_by (fun (r : Reconstruct.rel_row) -> sanitize_ident r.entity_type) rows in
  let base_hdr =
    [ "key"; "stream"; "epoch"; "rev"; "lsn"; "valid_from_ms"; "valid_to_ms";
      "kind"; "schema"; "author"; "payload" ]
  in
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | (tbl_name, items) :: rest ->
        let extra_cols = Kuzu_schema.infer_columns items in
        let buf = Buffer.create (256 + List.length items * 112) in
        Buffer.add_string buf (csv_row (base_hdr @ List.map (fun (c : Kuzu_schema.col_spec) -> c.col_name) extra_cols));
        List.iter
          (fun (r : Reconstruct.rel_row) ->
            let vt = match r.valid_to_ms with None -> "" | Some v -> Int64.to_string v in
            let pfields = Kuzu_schema.parse_payload_fields r.payload in
            let extra_vals = List.map (fun c -> Kuzu_schema.extract_value c pfields) extra_cols in
            Buffer.add_string buf
              (csv_row
                 ([
                    r.key; r.stream; Int64.to_string r.epoch; Int64.to_string r.rev;
                    Int64.to_string r.lsn; Int64.to_string r.valid_from_ms; vt;
                    kind_str r.kind; r.schema; r.author; r.payload;
                  ]
                 @ extra_vals)))
          items;
        let fname = Printf.sprintf "nodes_%s.csv" tbl_name in
        let* () = write_file (Filename.concat out_dir fname) (Buffer.contents buf) in
        loop ((tbl_name, fname, extra_cols) :: acc) rest
  in
  loop [] by_type

let write_rels ~out_dir (snap : Reconstruct.snapshot) =
  let live_keys = Hashtbl.create (max 16 (List.length snap.rows * 2)) in
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      Hashtbl.replace live_keys (r.stream, sanitize_ident r.entity_type, r.key) ())
    snap.rows;
  let obs_map = Hashtbl.create 16 in
  List.iter
    (fun (o : Reconstruct.ref_observation) ->
      let k =
        (o.source_stream, sanitize_ident o.source_type, o.source_key, sanitize_ident o.edge_kind,
         sanitize_ident o.target_type, o.target_key)
      in
      Hashtbl.replace obs_map k (obs_status_detail o.status))
    snap.ref_observations;
  let resolved_edges =
    List.concat_map
      (fun (r : Reconstruct.rel_row) ->
        let st = sanitize_ident r.entity_type in
        List.filter_map
          (fun (e : Frame.ref_edge) ->
            let dt = sanitize_ident e.target_type and ek = sanitize_ident e.edge_kind in
            if Hashtbl.mem live_keys (e.target_stream, dt, e.target_key) then
              let status, detail =
                Option.value
                  (Hashtbl.find_opt obs_map (r.stream, st, r.key, ek, dt, e.target_key))
                  ~default:("ok", "")
              in
              Some (ek, st, dt, r.key, e.target_key, r.rev, e.target_rev, status, detail)
            else None)
          r.refs)
      snap.rows
  in
  let by_rel = group_by (fun (ek, st, dt, _, _, _, _, _, _) -> (ek, st, dt)) resolved_edges in
  let header = csv_row [ "from_key"; "to_key"; "src_rev"; "target_rev"; "status"; "detail" ] in
  let rec loop acc total = function
    | [] -> Ok (List.rev acc, total)
    | ((ek, st, dt), items) :: rest ->
        let buf = Buffer.create (128 + List.length items * 64) in
        Buffer.add_string buf header;
        List.iter
          (fun (_, _, _, fk, tk, srev, trev, status, detail) ->
            let trev_s = match trev with None -> "-1" | Some v -> Int64.to_string v in
            Buffer.add_string buf
              (csv_row [ fk; tk; Int64.to_string srev; trev_s; status; detail ]))
          items;
        let fname = Printf.sprintf "rel_%s__%s__to__%s.csv" ek st dt in
        let* () = write_file (Filename.concat out_dir fname) (Buffer.contents buf) in
        loop (((ek, st, dt), fname) :: acc) (total + List.length items) rest
  in
  loop [] 0 by_rel

let write_observations ~out_dir (obs : Reconstruct.ref_observation list) =
  let buf = Buffer.create 256 in
  Buffer.add_string buf
    (csv_row
       [ "id"; "source_type"; "source_key"; "source_rev"; "edge_kind";
         "target_type"; "target_key"; "status"; "detail" ]);
  List.iteri
    (fun i (o : Reconstruct.ref_observation) ->
      let status, detail = obs_status_detail o.status in
      Buffer.add_string buf
        (csv_row
           [
             Printf.sprintf "obs-%d" i; sanitize_ident o.source_type; o.source_key;
             Int64.to_string o.source_rev; sanitize_ident o.edge_kind;
             sanitize_ident o.target_type; o.target_key; status; detail;
           ]))
    obs;
  write_file (Filename.concat out_dir "observations.csv") (Buffer.contents buf)

let write_meta ~out_dir (snap : Reconstruct.snapshot) ~node_count ~edge_count ~obs_count =
  let buf = Buffer.create 256 in
  Buffer.add_string buf
    (csv_row
       [ "id"; "lineage"; "stream"; "known_at"; "valid_at"; "projector_version";
         "canonical_hash"; "node_count"; "edge_count"; "observation_count" ]);
  Buffer.add_string buf
    (csv_row
       [
         "snapshot"; snap.lineage; snap.stream; Int64.to_string snap.known_at;
         Int64.to_string snap.valid_at; snap.projector_version; snap.canonical_hash;
         string_of_int node_count; string_of_int edge_count; string_of_int obs_count;
       ]);
  write_file (Filename.concat out_dir "snapshot_meta.csv") (Buffer.contents buf)

let build_cypher ~out_dir ~node_files ~rel_files =
  let b = Buffer.create 1024 in
  let p s = Filename.concat out_dir s in
  Buffer.add_string b "// Generated by Recollect KuzuDB Temporal Graph Projector\n\n";
  Buffer.add_string b
    "CREATE NODE TABLE IF NOT EXISTS recollect_snapshot_meta (id STRING, lineage STRING, stream STRING, known_at INT64, valid_at INT64, projector_version STRING, canonical_hash STRING, node_count INT64, edge_count INT64, observation_count INT64, PRIMARY KEY (id));\n";
  Buffer.add_string b
    "CREATE NODE TABLE IF NOT EXISTS recollect_ref_observations (id STRING, source_type STRING, source_key STRING, source_rev INT64, edge_kind STRING, target_type STRING, target_key STRING, status STRING, detail STRING, PRIMARY KEY (id));\n";
  List.iter
    (fun (tbl, _, extra_cols) ->
      let extra_ddl =
        extra_cols
        |> List.map (fun (c : Kuzu_schema.col_spec) ->
               Printf.sprintf ", %s %s" c.col_name (Kuzu_schema.kuzu_type_name c.typ))
        |> String.concat ""
      in
      Printf.bprintf b
        "CREATE NODE TABLE IF NOT EXISTS %s (key STRING, stream STRING, epoch INT64, rev INT64, lsn INT64, valid_from_ms INT64, valid_to_ms INT64, kind STRING, schema STRING, author STRING, payload STRING%s, PRIMARY KEY (key));\n"
        tbl extra_ddl)
    node_files;
  let rels_by_kind = group_by (fun ((ek, _, _), _) -> ek) rel_files in
  List.iter
    (fun (ek, entries) ->
      let pairs =
        entries
        |> List.map (fun ((_, st, dt), _) -> Printf.sprintf "FROM %s TO %s" st dt)
        |> String.concat ", "
      in
      Printf.bprintf b
        "CREATE REL TABLE IF NOT EXISTS %s (%s, src_rev INT64, target_rev INT64, status STRING, detail STRING);\n"
        ek pairs)
    rels_by_kind;
  Buffer.add_char b '\n';
  Printf.bprintf b "COPY recollect_snapshot_meta FROM '%s' (header=true);\n" (p "snapshot_meta.csv");
  Printf.bprintf b "COPY recollect_ref_observations FROM '%s' (header=true);\n" (p "observations.csv");
  List.iter
    (fun (tbl, fname, _) -> Printf.bprintf b "COPY %s FROM '%s' (header=true);\n" tbl (p fname))
    node_files;
  List.iter
    (fun ((ek, st, dt), fname) ->
      let single = match List.assoc_opt ek rels_by_kind with Some [ _ ] -> true | _ -> false in
      if single then Printf.bprintf b "COPY %s FROM '%s' (header=true);\n" ek (p fname)
      else Printf.bprintf b "COPY %s FROM '%s' (from='%s', to='%s', header=true);\n" ek (p fname) st dt)
    rel_files;
  Buffer.contents b

let export_snapshot ~out_dir (snap : Reconstruct.snapshot) : (export_summary, string) result =
  let* () = Disk_io.mkdir_p out_dir in
  let* node_files = write_nodes ~out_dir snap.rows in
  let* rel_files, edge_count = write_rels ~out_dir snap in
  let obs_count = List.length snap.ref_observations and node_count = List.length snap.rows in
  let* () = write_observations ~out_dir snap.ref_observations in
  let* () = write_meta ~out_dir snap ~node_count ~edge_count ~obs_count in
  let cypher_path = Filename.concat out_dir "load.cypher" in
  let* () = write_file cypher_path (build_cypher ~out_dir ~node_files ~rel_files) in
  let node_tables = List.map (fun (t, _, _) -> t) node_files in
  let rel_tables = List.map (fun ((ek, _, _), _) -> ek) rel_files |> List.sort_uniq String.compare in
  let manifest_path = Filename.concat out_dir "manifest.json" in
  let manifest =
    JObject
      [
        ("lineage", JString snap.lineage); ("stream", JString snap.stream);
        ("known_at", JInt snap.known_at); ("valid_at", JInt snap.valid_at);
        ("projector_version", JString snap.projector_version);
        ("canonical_hash", JString snap.canonical_hash);
        ("node_tables", JArray (List.map (fun s -> JString s) node_tables));
        ("rel_tables", JArray (List.map (fun s -> JString s) rel_tables));
        ("node_count", JInt (Int64.of_int node_count));
        ("edge_count", JInt (Int64.of_int edge_count));
        ("observation_count", JInt (Int64.of_int obs_count));
        ("cypher_path", JString cypher_path);
      ]
  in
  let* () = write_file manifest_path (json_to_string manifest ^ "\n") in
  Ok
    {
      out_dir; lineage = snap.lineage; stream = snap.stream; known_at = snap.known_at;
      valid_at = snap.valid_at; canonical_hash = snap.canonical_hash; node_tables; rel_tables;
      node_count; edge_count; observation_count = obs_count; cypher_path; manifest_path;
    }
