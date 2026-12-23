(* Continuous /v1/replay PostgreSQL feed provider with atomic cursor. *)

open Recollect
open Pg_feed_codec

let ( let* ) = Result.bind

type cursor = { lineage : string; stream : string; last_lsn : int64; applied_frames : int64 }

type batch_sql = { from_lsn : int64; to_lsn : int64; frame_count : int; sql : string; next_cursor : cursor }

let empty_cursor ?(lineage = "") ?(stream = "") () =
  { lineage; stream; last_lsn = 0L; applied_frames = 0L }

let parse_replay_json = Pg_feed_codec.parse_replay_json

let entity_ddl tbl =
  Printf.sprintf
    "CREATE TABLE IF NOT EXISTS %s (\n\
    \  lineage TEXT NOT NULL, stream TEXT NOT NULL, entity_type TEXT NOT NULL, entity_key TEXT NOT NULL,\n\
    \  epoch BIGINT NOT NULL, rev BIGINT NOT NULL, lsn BIGINT NOT NULL,\n\
    \  valid_from_ms BIGINT NOT NULL, valid_to_ms BIGINT, kind TEXT NOT NULL,\n\
    \  schema_id TEXT NOT NULL DEFAULT '', author TEXT NOT NULL DEFAULT '',\n\
    \  payload_text TEXT NOT NULL, refs_json TEXT NOT NULL DEFAULT '[]', projector_version TEXT NOT NULL,\n\
    \  PRIMARY KEY (lineage, stream, entity_type, entity_key)\n\
     );\n" tbl

let emit_ddl buf tables =
  Buffer.add_string buf
    "CREATE TABLE IF NOT EXISTS recollect_feed_cursor (\n\
    \  lineage TEXT NOT NULL, stream TEXT NOT NULL, last_lsn BIGINT NOT NULL,\n\
    \  applied_frames BIGINT NOT NULL DEFAULT 0, updated_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),\n\
    \  PRIMARY KEY (lineage, stream)\n\
     );\n";
  Buffer.add_string buf (entity_ddl "recollect_entities");
  Buffer.add_string buf
    "CREATE TABLE IF NOT EXISTS recollect_feed_log (\n\
    \  lineage TEXT NOT NULL, stream TEXT NOT NULL, lsn BIGINT NOT NULL,\n\
    \  epoch BIGINT NOT NULL, rev BIGINT NOT NULL, entity_type TEXT NOT NULL, entity_key TEXT NOT NULL,\n\
    \  kind TEXT NOT NULL, retract_target_lsn BIGINT, valid_from_ms BIGINT NOT NULL, valid_to_ms BIGINT,\n\
    \  commit_ts_ms BIGINT NOT NULL, schema_id TEXT NOT NULL DEFAULT '', author TEXT NOT NULL DEFAULT '',\n\
    \  payload_text TEXT NOT NULL, refs_json TEXT NOT NULL DEFAULT '[]',\n\
    \  PRIMARY KEY (lineage, stream, lsn)\n\
     );\n\
     CREATE OR REPLACE VIEW recollect_messages AS\n\
    \  SELECT * FROM recollect_entities WHERE entity_type = 'message';\n\
     CREATE OR REPLACE VIEW recollect_refs AS\n\
    \  SELECT e.lineage, e.stream, e.entity_type AS source_type, e.entity_key AS source_key, e.rev AS source_rev,\n\
    \         r->>'edge_kind' AS edge_kind, r->>'target_stream' AS target_stream,\n\
    \         r->>'target_type' AS target_type, r->>'target_key' AS target_key,\n\
    \         (r->>'target_rev')::BIGINT AS target_rev\n\
    \  FROM recollect_entities e, LATERAL jsonb_array_elements(e.refs_json::jsonb) AS r;\n\
     CREATE INDEX IF NOT EXISTS recollect_entities_type_lsn_idx\n\
    \  ON recollect_entities (lineage, stream, entity_type, lsn);\n\
     CREATE INDEX IF NOT EXISTS recollect_feed_log_type_lsn_idx\n\
    \  ON recollect_feed_log (lineage, stream, entity_type, lsn);\n";
  List.iter (fun tbl -> Buffer.add_string buf (entity_ddl tbl)) tables

let emit_upsert buf tbl (f : Frame.t) refs_s =
  Buffer.add_string buf
    (Printf.sprintf
       "INSERT INTO %s (lineage, stream, entity_type, entity_key, epoch, rev, lsn, valid_from_ms, valid_to_ms, kind, schema_id, author, payload_text, refs_json, projector_version)\n\
        SELECT %s, %s, %s, %s, %Ld, %Ld, %Ld, %Ld, %s, 'live', %s, %s, %s, %s, 'pg_feed.v1'\n\
        WHERE NOT EXISTS (SELECT 1 FROM recollect_feed_cursor WHERE lineage = %s AND stream = %s AND last_lsn >= %Ld)\n\
        ON CONFLICT (lineage, stream, entity_type, entity_key) DO UPDATE SET\n\
        \  epoch = EXCLUDED.epoch, rev = EXCLUDED.rev, lsn = EXCLUDED.lsn,\n\
        \  valid_from_ms = EXCLUDED.valid_from_ms, valid_to_ms = EXCLUDED.valid_to_ms,\n\
        \  kind = EXCLUDED.kind, schema_id = EXCLUDED.schema_id, author = EXCLUDED.author,\n\
        \  payload_text = EXCLUDED.payload_text, refs_json = EXCLUDED.refs_json,\n\
        \  projector_version = EXCLUDED.projector_version\n\
        WHERE %s.lsn < EXCLUDED.lsn;\n"
       tbl (sql_str f.lineage) (sql_str f.stream) (sql_str f.entity_type) (sql_str f.key)
       f.epoch f.rev f.lsn f.valid_from_ms (sql_opt_i64 f.valid_to_ms)
       (sql_str f.schema) (sql_str f.author) (sql_str f.payload) (sql_str refs_s)
       (sql_str f.lineage) (sql_str f.stream) f.lsn tbl)

let emit_audit buf (f : Frame.t) ~kind_label ~retract_target refs_s =
  Buffer.add_string buf
    (Printf.sprintf
       "INSERT INTO recollect_feed_log (lineage, stream, lsn, epoch, rev, entity_type, entity_key, kind, retract_target_lsn, valid_from_ms, valid_to_ms, commit_ts_ms, schema_id, author, payload_text, refs_json)\n\
        VALUES (%s, %s, %Ld, %Ld, %Ld, %s, %s, %s, %s, %Ld, %s, %Ld, %s, %s, %s, %s)\n\
        ON CONFLICT (lineage, stream, lsn) DO NOTHING;\n"
       (sql_str f.lineage) (sql_str f.stream) f.lsn f.epoch f.rev (sql_str f.entity_type)
       (sql_str f.key) (sql_str kind_label) (sql_opt_i64 retract_target) f.valid_from_ms
       (sql_opt_i64 f.valid_to_ms) f.commit_ts_ms (sql_str f.schema) (sql_str f.author)
       (sql_str f.payload) (sql_str refs_s))

let emit_frame buf (f : Frame.t) =
  let refs_s = refs_to_json f.refs and tbl = entity_table f.entity_type in
  match f.kind with
  | Frame.Live ->
      emit_upsert buf "recollect_entities" f refs_s;
      emit_upsert buf tbl f refs_s;
      emit_audit buf f ~kind_label:"live" ~retract_target:None refs_s
  | Frame.Tombstone ->
      let del t =
        Printf.sprintf
          "DELETE FROM %s WHERE lineage = %s AND stream = %s AND entity_type = %s AND entity_key = %s AND lsn < %Ld;\n"
          t (sql_str f.lineage) (sql_str f.stream) (sql_str f.entity_type) (sql_str f.key) f.lsn
      in
      Buffer.add_string buf (del "recollect_entities");
      Buffer.add_string buf (del tbl);
      emit_audit buf f ~kind_label:"tombstone" ~retract_target:None refs_s
  | Frame.Retract target_lsn ->
      let del t =
        Printf.sprintf "DELETE FROM %s WHERE lineage = %s AND stream = %s AND lsn = %Ld;\n"
          t (sql_str f.lineage) (sql_str f.stream) target_lsn
      in
      Buffer.add_string buf (del "recollect_entities");
      Buffer.add_string buf (del tbl);
      emit_audit buf f ~kind_label:"retract" ~retract_target:(Some target_lsn) refs_s
  | Frame.Omitted { reason; _ } ->
      emit_audit buf f ~kind_label:("omitted:" ^ reason) ~retract_target:None refs_s

let validate_batch ~cursor (frames : Frame.t list) =
  match frames with
  | [] -> Ok (cursor.lineage, cursor.stream, cursor.last_lsn)
  | first :: _ ->
      let* lin =
        if cursor.lineage <> "" then Ok cursor.lineage
        else if cursor.last_lsn <> 0L then Error "empty cursor lineage requires last_lsn = 0"
        else if first.lineage = "" then Error "frame has empty lineage"
        else Ok first.lineage
      in
      let* st =
        if cursor.stream <> "" then Ok cursor.stream
        else if first.stream = "" then Error "frame has empty stream"
        else Ok first.stream
      in
      let rec check prev = function
        | [] -> Ok (lin, st, prev)
        | (f : Frame.t) :: tl ->
            if f.lineage <> lin then
              Error (Printf.sprintf "lineage mismatch at lsn %Ld: expected %s, got %s" f.lsn lin f.lineage)
            else if f.stream <> st then
              Error (Printf.sprintf "stream mismatch at lsn %Ld: expected %s, got %s" f.lsn st f.stream)
            else if f.lsn <= prev then
              Error (Printf.sprintf "non-monotonic lsn %Ld (previous %Ld)" f.lsn prev)
            else check f.lsn tl
      in
      check cursor.last_lsn frames

let unique_tables frames =
  frames |> List.map (fun (f : Frame.t) -> entity_table f.entity_type) |> List.sort_uniq String.compare

let emit_cursor_advance buf (c : cursor) =
  Buffer.add_string buf
    (Printf.sprintf
       "INSERT INTO recollect_feed_cursor (lineage, stream, last_lsn, applied_frames, updated_at)\n\
        VALUES (%s, %s, %Ld, %Ld, NOW())\n\
        ON CONFLICT (lineage, stream) DO UPDATE SET\n\
        \  last_lsn = EXCLUDED.last_lsn, applied_frames = EXCLUDED.applied_frames, updated_at = NOW()\n\
        WHERE recollect_feed_cursor.last_lsn < EXCLUDED.last_lsn;\n"
       (sql_str c.lineage) (sql_str c.stream) c.last_lsn c.applied_frames)

let emit_tx ~reset ~next_cursor frames =
  let tables = unique_tables frames in
  let buf = Buffer.create (max 1024 (List.length frames * 512)) in
  Buffer.add_string buf "BEGIN;\n";
  emit_ddl buf tables;
  if reset then (
    let del_scope t =
      Buffer.add_string buf
        (Printf.sprintf "DELETE FROM %s WHERE lineage = %s AND stream = %s;\n"
           t (sql_str next_cursor.lineage) (sql_str next_cursor.stream))
    in
    del_scope "recollect_entities";
    List.iter del_scope tables;
    del_scope "recollect_feed_log";
    del_scope "recollect_feed_cursor");
  List.iter (emit_frame buf) frames;
  emit_cursor_advance buf next_cursor;
  Buffer.add_string buf "COMMIT;\n";
  Buffer.contents buf

let generate_delta_sql ~cursor ~frames =
  match frames with
  | [] ->
      Ok { from_lsn = cursor.last_lsn; to_lsn = cursor.last_lsn; frame_count = 0; sql = ""; next_cursor = cursor }
  | first :: _ ->
      let* lin, st, to_lsn = validate_batch ~cursor frames in
      let frame_count = List.length frames in
      let next_cursor =
        { lineage = lin; stream = st; last_lsn = to_lsn;
          applied_frames = Int64.add cursor.applied_frames (Int64.of_int frame_count) }
      in
      let sql = emit_tx ~reset:false ~next_cursor frames in
      Ok { from_lsn = first.lsn; to_lsn; frame_count; sql; next_cursor }

let generate_rebuild_sql ~stream ~frames =
  if String.trim stream = "" then Error "rebuild requires non-empty stream"
  else
    match frames with
    | [] ->
        let buf = Buffer.create 512 in
        Buffer.add_string buf "BEGIN;\n";
        emit_ddl buf [];
        Buffer.add_string buf
          (Printf.sprintf
             "DELETE FROM recollect_entities WHERE stream = %s;\n\
              DELETE FROM recollect_feed_log WHERE stream = %s;\n\
              DELETE FROM recollect_feed_cursor WHERE stream = %s;\n\
              COMMIT;\n"
             (sql_str stream) (sql_str stream) (sql_str stream));
        let next_cursor = { lineage = ""; stream; last_lsn = 0L; applied_frames = 0L } in
        Ok { from_lsn = 0L; to_lsn = 0L; frame_count = 0; sql = Buffer.contents buf; next_cursor }
    | _ ->
        let init = { lineage = ""; stream; last_lsn = 0L; applied_frames = 0L } in
        let* lin, st, to_lsn = validate_batch ~cursor:init frames in
        let frame_count = List.length frames in
        let next_cursor = { lineage = lin; stream = st; last_lsn = to_lsn; applied_frames = Int64.of_int frame_count } in
        let sql = emit_tx ~reset:true ~next_cursor frames in
        Ok { from_lsn = 0L; to_lsn; frame_count; sql; next_cursor }

let save_feed_cursor ~path (c : cursor) =
  let open Http_json in
  let obj =
    JObject [
      ("lineage", JString c.lineage); ("stream", JString c.stream);
      ("last_lsn", JInt c.last_lsn); ("applied_frames", JInt c.applied_frames);
    ]
  in
  atomic_write ~path (json_to_string obj ^ "\n")

let load_feed_cursor ~path =
  try
    let raw = In_channel.with_open_bin path In_channel.input_all in
    match Http_json.Json_parser.parse raw with
    | Ok (Http_json.JObject fs) -> (
        match (req_str fs "lineage", req_str fs "stream", req_i64 fs "last_lsn", req_i64 fs "applied_frames") with
        | Ok lineage, Ok stream, Ok last_lsn, Ok applied_frames -> Some { lineage; stream; last_lsn; applied_frames }
        | _ -> None)
    | _ -> None
  with Sys_error _ -> None

let write_sql_dir_sink ~dir (batch : batch_sql) =
  if batch.frame_count = 0 && batch.sql = "" then Ok ""
  else
    let path = Filename.concat dir (Printf.sprintf "batch-%Ld-%Ld.sql" batch.from_lsn batch.to_lsn) in
    let* () = atomic_write ~path batch.sql in
    Ok path

let apply_delta ~cursor ~frames ~apply_sql =
  let* batch = generate_delta_sql ~cursor ~frames in
  if batch.frame_count = 0 then Ok batch
  else let* () = apply_sql batch.sql in Ok batch

let apply_rebuild ~stream ~frames ~apply_sql =
  let* batch = generate_rebuild_sql ~stream ~frames in
  let* () = apply_sql batch.sql in
  Ok batch
