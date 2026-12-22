(* Reviewable PostgreSQL projector DDL/DML generator, durable cursor
   persistence, and canonical BLAKE2B-256 convergence verification. *)

open Recollect

let ( let* ) = Result.bind

(* ------------------------------------------------------------------------- *)
(* SQL literal escaping and identifier normalization                         *)
(* ------------------------------------------------------------------------- *)

let has_control_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else if Char.code s.[i] < 0x20 || s.[i] = '\x7f' then true
    else loop (i + 1)
  in
  loop 0

let sql_string (s : string) : string =
  let len = String.length s in
  if not (has_control_chars s) then (
    let buf = Buffer.create (len + 2) in
    Buffer.add_char buf '\'';
    for i = 0 to len - 1 do
      match s.[i] with
      | '\'' -> Buffer.add_string buf "''"
      | c -> Buffer.add_char buf c
    done;
    Buffer.add_char buf '\'';
    Buffer.contents buf)
  else
    let buf = Buffer.create (len + 8) in
    Buffer.add_string buf "E'";
    for i = 0 to len - 1 do
      match s.[i] with
      | '\'' -> Buffer.add_string buf "''"
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\000' -> () (* PostgreSQL TEXT cannot contain NUL bytes. *)
      | c when Char.code c < 0x20 || c = '\x7f' ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c
    done;
    Buffer.add_char buf '\'';
    Buffer.contents buf

let sql_opt_int64 = function
  | None -> "NULL"
  | Some v -> Int64.to_string v

let sql_comment_safe (s : string) : string =
  let buf = Buffer.create (String.length s) in
  for i = 0 to String.length s - 1 do
    match s.[i] with
    | '\n' | '\r' -> Buffer.add_char buf ' '
    | c -> Buffer.add_char buf c
  done;
  Buffer.contents buf

let sanitize_ident (raw : string) : string =
  let lower = String.lowercase_ascii raw in
  let buf = Buffer.create (String.length lower) in
  let last_was_us = ref false in
  for i = 0 to String.length lower - 1 do
    match lower.[i] with
    | ('a' .. 'z' | '0' .. '9') as c ->
        Buffer.add_char buf c;
        last_was_us := false
    | _ ->
        if (not !last_was_us) && Buffer.length buf > 0 then (
          Buffer.add_char buf '_';
          last_was_us := true)
  done;
  let s = Buffer.contents buf in
  let s =
    let n = String.length s in
    if n > 0 && s.[n - 1] = '_' then String.sub s 0 (n - 1) else s
  in
  let s =
    if s = "" then "unnamed"
    else
      match s.[0] with
      | '0' .. '9' -> "t_" ^ s
      | _ -> s
  in
  if String.length s > 44 then String.sub s 0 44 else s

let entity_table_name (entity_type : string) : string =
  "recollect_entity_" ^ sanitize_ident entity_type

(* ------------------------------------------------------------------------- *)
(* JSON helpers for refs_json column and durable cursor file                 *)
(* ------------------------------------------------------------------------- *)

let json_escape_into buf s =
  Buffer.add_char buf '"';
  for i = 0 to String.length s - 1 do
    match s.[i] with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | c when Char.code c < 0x20 ->
        Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char buf c
  done;
  Buffer.add_char buf '"'

let refs_to_json_string (refs : Frame.ref_edge list) : string =
  let buf = Buffer.create 64 in
  Buffer.add_char buf '[';
  List.iteri
    (fun idx (e : Frame.ref_edge) ->
      if idx > 0 then Buffer.add_char buf ',';
      Buffer.add_string buf "{\"edge_kind\":";
      json_escape_into buf e.edge_kind;
      Buffer.add_string buf ",\"target_stream\":";
      json_escape_into buf e.target_stream;
      Buffer.add_string buf ",\"target_type\":";
      json_escape_into buf e.target_type;
      Buffer.add_string buf ",\"target_key\":";
      json_escape_into buf e.target_key;
      Buffer.add_string buf ",\"target_rev\":";
      (match e.target_rev with
      | None -> Buffer.add_string buf "null"
      | Some r -> Buffer.add_string buf (Int64.to_string r));
      Buffer.add_char buf '}')
    refs;
  Buffer.add_char buf ']';
  Buffer.contents buf

let kind_to_sql_label = function
  | Frame.Live -> "live"
  | Frame.Tombstone -> "tombstone"
  | Frame.Retract lsn -> Printf.sprintf "retract:%Ld" lsn
  | Frame.Omitted { reason; _ } -> Printf.sprintf "omitted:%s" reason

let kind_to_hash_string = function
  | Frame.Live -> "LIVE"
  | Frame.Tombstone -> "TOMBSTONE"
  | Frame.Retract lsn -> Printf.sprintf "RETRACT(%Ld)" lsn
  | Frame.Omitted { size; digest_hex; reason } ->
      Printf.sprintf "OMITTED(%d,%s,%s)" size digest_hex reason

(* ------------------------------------------------------------------------- *)
(* Reviewable PostgreSQL DDL generation                                      *)
(* ------------------------------------------------------------------------- *)

let entity_table_ddl (table_name : string) : string =
  Printf.sprintf
    {|CREATE TABLE IF NOT EXISTS %s (
  lineage TEXT NOT NULL,
  stream TEXT NOT NULL,
  entity_type TEXT NOT NULL,
  entity_key TEXT NOT NULL,
  epoch BIGINT NOT NULL,
  rev BIGINT NOT NULL,
  lsn BIGINT NOT NULL,
  valid_from_ms BIGINT NOT NULL,
  valid_to_ms BIGINT,
  kind TEXT NOT NULL,
  schema_id TEXT NOT NULL DEFAULT '',
  author TEXT NOT NULL DEFAULT '',
  payload_text TEXT NOT NULL,
  refs_json TEXT NOT NULL DEFAULT '[]',
  projector_version TEXT NOT NULL,
  PRIMARY KEY (lineage, stream, entity_type, entity_key)
);
ALTER TABLE %s ADD COLUMN IF NOT EXISTS schema_id TEXT NOT NULL DEFAULT '';
ALTER TABLE %s ADD COLUMN IF NOT EXISTS author TEXT NOT NULL DEFAULT '';
|}
    table_name table_name table_name

let generate_ddl ~stream ~entity_types : string =
  let buf = Buffer.create 1024 in
  Buffer.add_string buf
    (Printf.sprintf
       "-- Recollect PostgreSQL Projector DDL (review before applying)\n\
        -- Stream: %s\n\n"
       (sql_comment_safe stream));
  Buffer.add_string buf
    {|CREATE TABLE IF NOT EXISTS recollect_checkpoints (
  lineage TEXT NOT NULL,
  stream TEXT NOT NULL,
  projector_version TEXT NOT NULL,
  known_at BIGINT NOT NULL,
  valid_at BIGINT NOT NULL,
  canonical_hash TEXT NOT NULL,
  row_count INTEGER NOT NULL DEFAULT 0,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
  PRIMARY KEY (lineage, stream, projector_version)
);

|};
  Buffer.add_string buf (entity_table_ddl "recollect_entities");
  Buffer.add_string buf
    {|
CREATE INDEX IF NOT EXISTS idx_recollect_entities_stream_lsn
  ON recollect_entities (lineage, stream, lsn);
CREATE INDEX IF NOT EXISTS idx_recollect_entities_valid_window
  ON recollect_entities (stream, entity_type, valid_from_ms, valid_to_ms);
|};
  let unique_tables =
    let seen = Hashtbl.create 16 in
    entity_types
    |> List.filter_map (fun et ->
           let trimmed = String.trim et in
           if trimmed = "" then None
           else
             let tbl = entity_table_name trimmed in
             if Hashtbl.mem seen tbl then None
             else (
               Hashtbl.replace seen tbl ();
               Some (trimmed, tbl)))
  in
  List.iter
    (fun (et, tbl) ->
      Buffer.add_string buf
        (Printf.sprintf "\n-- Normalized projection table for entity_type=%s\n"
           (sql_comment_safe et));
      Buffer.add_string buf (entity_table_ddl tbl))
    unique_tables;
  Buffer.contents buf

(* ------------------------------------------------------------------------- *)
(* Transactional idempotent UPSERT SQL generation                            *)
(* ------------------------------------------------------------------------- *)

let compare_row (a : Reconstruct.rel_row) (b : Reconstruct.rel_row) : int =
  match String.compare a.stream b.stream with
  | 0 -> (
      match String.compare a.entity_type b.entity_type with
      | 0 -> (
          match String.compare a.key b.key with
          | 0 -> (
              match Int64.compare a.epoch b.epoch with
              | 0 -> (
                  match Int64.compare a.lsn b.lsn with
                  | 0 -> Int64.compare a.rev b.rev
                  | c -> c)
              | c -> c)
          | c -> c)
      | c -> c)
  | c -> c

let generate_upsert_sql (snap : Reconstruct.snapshot) : string =
  let sorted_rows = List.sort compare_row snap.rows in
  let buf = Buffer.create (max 512 (List.length sorted_rows * 256)) in
  Buffer.add_string buf
    (Printf.sprintf
       "-- Recollect PostgreSQL Projector Upsert Batch\n\
        -- Lineage: %s | Projector: %s | known_at=%Ld | valid_at=%Ld\n\
        -- Canonical Hash: %s\n\
        BEGIN;\n\n"
       (sql_comment_safe snap.lineage)
       (sql_comment_safe snap.projector_version)
       snap.known_at snap.valid_at
       (sql_comment_safe snap.canonical_hash));
  List.iter
    (fun (r : Reconstruct.rel_row) ->
      Buffer.add_string buf
        (Printf.sprintf
           "INSERT INTO recollect_entities (\
            lineage, stream, entity_type, entity_key, epoch, rev, lsn, \
            valid_from_ms, valid_to_ms, kind, schema_id, author, payload_text, \
            refs_json, projector_version)\n\
            VALUES (%s, %s, %s, %s, %Ld, %Ld, %Ld, %Ld, %s, %s, %s, %s, %s, %s, %s)\n\
            ON CONFLICT (lineage, stream, entity_type, entity_key) DO UPDATE SET\n\
            \  epoch = EXCLUDED.epoch,\n\
            \  rev = EXCLUDED.rev,\n\
            \  lsn = EXCLUDED.lsn,\n\
            \  valid_from_ms = EXCLUDED.valid_from_ms,\n\
            \  valid_to_ms = EXCLUDED.valid_to_ms,\n\
            \  kind = EXCLUDED.kind,\n\
            \  schema_id = EXCLUDED.schema_id,\n\
            \  author = EXCLUDED.author,\n\
            \  payload_text = EXCLUDED.payload_text,\n\
            \  refs_json = EXCLUDED.refs_json,\n\
            \  projector_version = EXCLUDED.projector_version;\n\n"
           (sql_string snap.lineage) (sql_string r.stream)
           (sql_string r.entity_type) (sql_string r.key) r.epoch r.rev r.lsn
           r.valid_from_ms
           (sql_opt_int64 r.valid_to_ms)
           (sql_string (kind_to_sql_label r.kind))
           (sql_string r.schema) (sql_string r.author)
           (sql_string r.payload)
           (sql_string (refs_to_json_string r.refs))
           (sql_string snap.projector_version)))
    sorted_rows;
  let streams_with_counts =
    let counts : (string, int) Hashtbl.t = Hashtbl.create 4 in
    List.iter
      (fun (r : Reconstruct.rel_row) ->
        let prev = Option.value (Hashtbl.find_opt counts r.stream) ~default:0 in
        Hashtbl.replace counts r.stream (prev + 1))
      sorted_rows;
    let items =
      Hashtbl.fold (fun s c acc -> (s, c) :: acc) counts []
      |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    in
    match items with [] -> [ ("default", 0) ] | xs -> xs
  in
  List.iter
    (fun (stream, row_count) ->
      Buffer.add_string buf
        (Printf.sprintf
           "INSERT INTO recollect_checkpoints (\
            lineage, stream, projector_version, known_at, valid_at, \
            canonical_hash, row_count, updated_at)\n\
            VALUES (%s, %s, %s, %Ld, %Ld, %s, %d, NOW())\n\
            ON CONFLICT (lineage, stream, projector_version) DO UPDATE SET\n\
            \  known_at = EXCLUDED.known_at,\n\
            \  valid_at = EXCLUDED.valid_at,\n\
            \  canonical_hash = EXCLUDED.canonical_hash,\n\
            \  row_count = EXCLUDED.row_count,\n\
            \  updated_at = NOW();\n\n"
           (sql_string snap.lineage) (sql_string stream)
           (sql_string snap.projector_version)
           snap.known_at snap.valid_at
           (sql_string snap.canonical_hash)
           row_count))
    streams_with_counts;
  Buffer.add_string buf "COMMIT;\n";
  Buffer.contents buf

(* ------------------------------------------------------------------------- *)
(* Canonical BLAKE2B-256 convergence verification                            *)
(* ------------------------------------------------------------------------- *)

let opt_int64_to_string = function
  | None -> "inf"
  | Some v -> Int64.to_string v

let canonical_rows_hash ~lineage ~projector_version
    (rows : Reconstruct.rel_row list) : string =
  let sorted = List.sort compare_row rows in
  let header =
    Printf.sprintf "pg_rows|lin=%s|proj=%s|count=%d" lineage projector_version
      (List.length sorted)
  in
  let row_parts =
    List.map
      (fun (r : Reconstruct.rel_row) ->
        let refs_s =
          r.refs
          |> List.map (fun (e : Frame.ref_edge) ->
                 Printf.sprintf "%s->%s/%s:%s@%s" e.edge_kind e.target_stream
                   e.target_type e.target_key (opt_int64_to_string e.target_rev))
          |> String.concat ";"
        in
        Printf.sprintf "row|%s/%s:%s|e=%Ld|r=%Ld|lsn=%Ld|[%Ld,%s)|%s|%S|%S|%s|%s"
          r.stream r.entity_type r.key r.epoch r.rev r.lsn r.valid_from_ms
          (opt_int64_to_string r.valid_to_ms)
          (kind_to_hash_string r.kind) r.schema r.author
          r.payload refs_s)
      sorted
  in
  Crc.blake2b_256_hex (header :: row_parts)

let verify_convergence ~(source : Reconstruct.snapshot)
    ~(projected_rows : Reconstruct.rel_row list) : (string, string) result =
  let source_hash =
    canonical_rows_hash ~lineage:source.lineage
      ~projector_version:source.projector_version source.rows
  in
  let projected_hash =
    canonical_rows_hash ~lineage:source.lineage
      ~projector_version:source.projector_version projected_rows
  in
  if source_hash = projected_hash then Ok source_hash
  else
    Error
      (Printf.sprintf
         "convergence hash mismatch: source=%s (%d rows) vs projected=%s (%d \
          rows)"
         source_hash (List.length source.rows) projected_hash
         (List.length projected_rows))

(* ------------------------------------------------------------------------- *)
(* Durable cursor persistence (JSON + atomic write + fsync + rename)         *)
(* ------------------------------------------------------------------------- *)

let rec write_all (fd : Unix.file_descr) (buf : bytes) (ofs : int) (len : int) :
    unit =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

let rec fsync_fd (fd : Unix.file_descr) : unit =
  try Unix.fsync fd with Unix.Unix_error (Unix.EINTR, _, _) -> fsync_fd fd

let fsync_dir (dir : string) : unit =
  let fd = Unix.openfile dir [ Unix.O_RDONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> fsync_fd fd)

let rec mkdir_p (dir : string) : (unit, string) result =
  if dir = "" || dir = "." || dir = "/" then Ok ()
  else
    match Unix.stat dir with
    | st ->
        if st.Unix.st_kind = Unix.S_DIR then Ok ()
        else Error (Printf.sprintf "path exists and is not a directory: %s" dir)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> (
        let parent = Filename.dirname dir in
        let parent_res = if parent = dir then Ok () else mkdir_p parent in
        match parent_res with
        | Error _ as e -> e
        | Ok () -> (
            try
              Unix.mkdir dir 0o755;
              fsync_dir parent;
              Ok ()
            with
            | Unix.Unix_error (Unix.EEXIST, _, _) -> Ok ()
            | Unix.Unix_error (err, fn, _) ->
                Error
                  (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err)))
        )
    | exception Unix.Unix_error (err, fn, _) ->
        Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err))

let cursor_tmp_seq = ref 0

let save_cursor ~path ~lineage ~stream ~lsn ~hash : (unit, string) result =
  let buf = Buffer.create 192 in
  Buffer.add_string buf "{\"lineage\":";
  json_escape_into buf lineage;
  Buffer.add_string buf ",\"stream\":";
  json_escape_into buf stream;
  Buffer.add_string buf ",\"lsn\":";
  Buffer.add_string buf (Int64.to_string lsn);
  Buffer.add_string buf ",\"hash\":";
  json_escape_into buf hash;
  Buffer.add_string buf "}\n";
  let payload = Buffer.contents buf in
  let dir = Filename.dirname path in
  let* () = mkdir_p dir in
  incr cursor_tmp_seq;
  let tmp_path =
    Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ()) !cursor_tmp_seq
  in
  try
    let fd =
      Unix.openfile tmp_path
        [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
        0o644
    in
    let closed = ref false in
    let cleanup () =
      if not !closed then (
        closed := true;
        try Unix.close fd with Unix.Unix_error _ -> ());
      try Unix.unlink tmp_path with Unix.Unix_error _ -> ()
    in
    try
      write_all fd (Bytes.unsafe_of_string payload) 0 (String.length payload);
      fsync_fd fd;
      closed := true;
      Unix.close fd;
      Unix.rename tmp_path path;
      fsync_dir dir;
      Ok ()
    with exn ->
      cleanup ();
      raise exn
  with Unix.Unix_error (err, fn, _) ->
    Error
      (Printf.sprintf "save_cursor(%s): %s: %s" path fn (Unix.error_message err))

(* Minimal self-contained JSON parser for cursor loading. *)
module Cursor_json = struct
  exception Parse_error

  type jval =
    | JNull
    | JBool of bool
    | JInt of int64
    | JString of string
    | JArray of jval list
    | JObject of (string * jval) list

  type st = {
    src : string;
    len : int;
    mutable pos : int;
  }

  let skip_ws s =
    while
      s.pos < s.len
      &&
      match s.src.[s.pos] with ' ' | '\t' | '\r' | '\n' -> true | _ -> false
    do
      s.pos <- s.pos + 1
    done

  let hex_digit = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (10 + Char.code c - Char.code 'a')
    | 'A' .. 'F' as c -> Some (10 + Char.code c - Char.code 'A')
    | _ -> None

  let read_hex4 s =
    if s.pos + 4 > s.len then raise Parse_error;
    let acc = ref 0 in
    for i = 0 to 3 do
      match hex_digit s.src.[s.pos + i] with
      | Some d -> acc := (!acc lsl 4) lor d
      | None -> raise Parse_error
    done;
    s.pos <- s.pos + 4;
    !acc

  let add_utf8 buf cp =
    if cp <= 0x7F then Buffer.add_char buf (Char.chr cp)
    else if cp <= 0x7FF then (
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else if cp <= 0xFFFF then (
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else (
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))

  let parse_string s =
    if s.pos >= s.len || s.src.[s.pos] <> '"' then raise Parse_error;
    s.pos <- s.pos + 1;
    let buf = Buffer.create 32 in
    let rec loop () =
      if s.pos >= s.len then raise Parse_error;
      let c = s.src.[s.pos] in
      s.pos <- s.pos + 1;
      match c with
      | '"' -> Buffer.contents buf
      | '\\' ->
          if s.pos >= s.len then raise Parse_error;
          let esc = s.src.[s.pos] in
          s.pos <- s.pos + 1;
          (match esc with
          | '"' -> Buffer.add_char buf '"'
          | '\\' -> Buffer.add_char buf '\\'
          | '/' -> Buffer.add_char buf '/'
          | 'b' -> Buffer.add_char buf '\b'
          | 'f' -> Buffer.add_char buf '\012'
          | 'n' -> Buffer.add_char buf '\n'
          | 'r' -> Buffer.add_char buf '\r'
          | 't' -> Buffer.add_char buf '\t'
          | 'u' ->
              let hi = read_hex4 s in
              if hi >= 0xD800 && hi <= 0xDBFF then (
                if
                  s.pos + 2 <= s.len
                  && s.src.[s.pos] = '\\'
                  && s.src.[s.pos + 1] = 'u'
                then (
                  s.pos <- s.pos + 2;
                  let lo = read_hex4 s in
                  if lo >= 0xDC00 && lo <= 0xDFFF then
                    let cp =
                      0x10000 + (((hi - 0xD800) lsl 10) lor (lo - 0xDC00))
                    in
                    add_utf8 buf cp
                  else raise Parse_error)
                else raise Parse_error)
              else if hi >= 0xDC00 && hi <= 0xDFFF then raise Parse_error
              else add_utf8 buf hi
          | _ -> raise Parse_error);
          loop ()
      | _ when Char.code c < 0x20 -> raise Parse_error
      | _ ->
          Buffer.add_char buf c;
          loop ()
    in
    loop ()

  let parse_int s =
    let start = s.pos in
    if s.pos < s.len && s.src.[s.pos] = '-' then s.pos <- s.pos + 1;
    let dstart = s.pos in
    while
      s.pos < s.len
      && match s.src.[s.pos] with '0' .. '9' -> true | _ -> false
    do
      s.pos <- s.pos + 1
    done;
    if s.pos = dstart then raise Parse_error;
    match Int64.of_string_opt (String.sub s.src start (s.pos - start)) with
    | Some n -> JInt n
    | None -> raise Parse_error

  let expect_lit s lit v =
    let n = String.length lit in
    if s.pos + n <= s.len && String.sub s.src s.pos n = lit then (
      s.pos <- s.pos + n;
      v)
    else raise Parse_error

  let rec parse_val s =
    skip_ws s;
    if s.pos >= s.len then raise Parse_error;
    match s.src.[s.pos] with
    | '"' -> JString (parse_string s)
    | '{' -> parse_obj s
    | '[' -> parse_arr s
    | 't' -> expect_lit s "true" (JBool true)
    | 'f' -> expect_lit s "false" (JBool false)
    | 'n' -> expect_lit s "null" JNull
    | '-' | '0' .. '9' -> parse_int s
    | _ -> raise Parse_error

  and parse_arr s =
    s.pos <- s.pos + 1;
    skip_ws s;
    if s.pos < s.len && s.src.[s.pos] = ']' then (
      s.pos <- s.pos + 1;
      JArray [])
    else
      let rec loop acc =
        let v = parse_val s in
        skip_ws s;
        if s.pos >= s.len then raise Parse_error;
        match s.src.[s.pos] with
        | ',' ->
            s.pos <- s.pos + 1;
            loop (v :: acc)
        | ']' ->
            s.pos <- s.pos + 1;
            JArray (List.rev (v :: acc))
        | _ -> raise Parse_error
      in
      loop []

  and parse_obj s =
    s.pos <- s.pos + 1;
    skip_ws s;
    if s.pos < s.len && s.src.[s.pos] = '}' then (
      s.pos <- s.pos + 1;
      JObject [])
    else
      let rec loop acc =
        skip_ws s;
        let k = parse_string s in
        skip_ws s;
        if s.pos >= s.len || s.src.[s.pos] <> ':' then raise Parse_error;
        s.pos <- s.pos + 1;
        let v = parse_val s in
        skip_ws s;
        if s.pos >= s.len then raise Parse_error;
        match s.src.[s.pos] with
        | ',' ->
            s.pos <- s.pos + 1;
            loop ((k, v) :: acc)
        | '}' ->
            s.pos <- s.pos + 1;
            JObject (List.rev ((k, v) :: acc))
        | _ -> raise Parse_error
      in
      loop []

  let parse src =
    let s = { src; len = String.length src; pos = 0 } in
    try
      let v = parse_val s in
      skip_ws s;
      if s.pos = s.len then Some v else None
    with Parse_error -> None
end

let read_file_opt path =
  try
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        let buf = Buffer.create 256 in
        let chunk = Bytes.create 1024 in
        let rec loop () =
          match Unix.read fd chunk 0 (Bytes.length chunk) with
          | 0 -> Some (Buffer.contents buf)
          | n ->
              Buffer.add_subbytes buf chunk 0 n;
              loop ()
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
        in
        loop ())
  with Unix.Unix_error _ -> None

let load_cursor ~path : (string * string * int64 * string) option =
  match read_file_opt path with
  | None -> None
  | Some raw -> (
      match Cursor_json.parse raw with
      | Some (Cursor_json.JObject fields) -> (
          match
            ( List.assoc_opt "lineage" fields,
              List.assoc_opt "stream" fields,
              List.assoc_opt "lsn" fields,
              List.assoc_opt "hash" fields )
          with
          | ( Some (Cursor_json.JString lineage),
              Some (Cursor_json.JString stream),
              Some (Cursor_json.JInt lsn),
              Some (Cursor_json.JString hash) ) ->
              Some (lineage, stream, lsn, hash)
          | _ -> None)
      | _ -> None)
