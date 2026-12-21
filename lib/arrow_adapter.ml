let literal s = "'" ^ String.concat "''" (String.split_on_char '\'' s) ^ "'"

let schema =
  let strings =
    [
      "lineage";
      "stream";
      "request_id";
      "entity_type";
      "key";
      "schema";
      "author";
      "payload";
      "record_hex";
      "kind";
      "header_crc";
      "payload_crc";
      "prev_frame_crc";
      "chain_crc";
    ]
  in
  let numbers =
    [
      "epoch";
      "lsn";
      "prev_key_lsn";
      "rev";
      "commit_ts_ms";
      "valid_from_ms";
      "valid_to_ms";
      "retract_lsn";
      "format";
    ]
  in
  let fields =
    List.map (fun k -> (k, "VARCHAR")) strings
    @ List.map (fun k -> (k, "BIGINT")) numbers
    @ [
        ( "refs",
          "STRUCT(edge_kind VARCHAR, target_stream VARCHAR, target_type \
           VARCHAR, target_key VARCHAR, target_rev BIGINT)[]" );
        ("omitted", "STRUCT(size BIGINT, digest_hex VARCHAR, reason VARCHAR)");
        ( "basis",
          "STRUCT(lineage VARCHAR, stream VARCHAR, epoch BIGINT, lsn BIGINT)[]" );
      ]
  in
  "{"
  ^ String.concat ","
      (List.map (fun (k, v) -> literal k ^ ":" ^ literal v) fields)
  ^ "}"

let convert ~executable ~source ~destination =
  let sql =
    "LOAD nanoarrow; COPY (SELECT * FROM read_json_auto(" ^ literal source
    ^ ", format='newline_delimited', maximum_object_size=268435456, columns="
    ^ schema ^ ")) TO " ^ literal destination ^ " (FORMAT ARROWS);"
  in
  let args = [| executable; "-batch"; "-no-agent"; ":memory:"; "-c"; sql |] in
  let pid =
    Unix.create_process executable args Unix.stdin Unix.stdout Unix.stderr
  in
  match snd (Unix.waitpid [] pid) with
  | Unix.WEXITED 0 -> ()
  | _ ->
      failwith
        "Arrow export failed: install DuckDB and its nanoarrow extension; \
         inspect converter diagnostics"
