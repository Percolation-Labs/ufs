(* Replay JSON decoding, SQL escaping, and atomic persistence for Pg_feed. *)

open Recollect

let ( let* ) = Result.bind

let has_ctrl s =
  let rec loop i =
    if i >= String.length s then false
    else if Char.code s.[i] < 0x20 || s.[i] = '\x7f' then true
    else loop (i + 1)
  in
  loop 0

let sql_str s =
  let buf = Buffer.create (String.length s + 8) in
  if not (has_ctrl s) then (
    Buffer.add_char buf '\'';
    String.iter (function '\'' -> Buffer.add_string buf "''" | c -> Buffer.add_char buf c) s;
    Buffer.add_char buf '\'')
  else (
    Buffer.add_string buf "E'";
    String.iter
      (function
        | '\'' -> Buffer.add_string buf "''"
        | '\\' -> Buffer.add_string buf "\\\\"
        | '\n' -> Buffer.add_string buf "\\n"
        | '\r' -> Buffer.add_string buf "\\r"
        | '\t' -> Buffer.add_string buf "\\t"
        | '\000' -> ()
        | c when Char.code c < 0x20 || c = '\x7f' ->
            Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
        | c -> Buffer.add_char buf c)
      s;
    Buffer.add_char buf '\'');
  Buffer.contents buf

let sql_opt_i64 = function None -> "NULL" | Some v -> Int64.to_string v

let sanitize_ident raw =
  let lower = String.lowercase_ascii raw and buf = Buffer.create (String.length raw) in
  let last_us = ref false in
  String.iter
    (function
      | ('a' .. 'z' | '0' .. '9') as c -> Buffer.add_char buf c; last_us := false
      | _ ->
          if (not !last_us) && Buffer.length buf > 0 then (
            Buffer.add_char buf '_'; last_us := true))
    lower;
  let s = Buffer.contents buf in
  let n = String.length s in
  let s = if n > 0 && s.[n - 1] = '_' then String.sub s 0 (n - 1) else s in
  let s = if s = "" then "unnamed" else match s.[0] with '0' .. '9' -> "t_" ^ s | _ -> s in
  if String.length s > 44 then String.sub s 0 44 else s

let reserved_tables = [ "entities"; "feed_log"; "feed_cursor"; "refs" ]

let schema_ident raw = sanitize_ident raw

let qualified_table ~schema name = schema_ident schema ^ "." ^ name

let entity_table ~schema et =
  let base = sanitize_ident et in
  let name = if List.mem base reserved_tables then "entity_" ^ base else base in
  qualified_table ~schema name

let refs_to_json refs =
  let open Http_json in
  let enc (e : Frame.ref_edge) =
    JObject [
      ("edge_kind", JString e.edge_kind); ("target_stream", JString e.target_stream);
      ("target_type", JString e.target_type); ("target_key", JString e.target_key);
      ("target_rev", match e.target_rev with None -> JNull | Some r -> JInt r);
    ]
  in
  json_to_string (JArray (List.map enc refs))

let req_str fs k =
  match List.assoc_opt k fs with
  | Some (Http_json.JString s) -> Ok s
  | Some _ -> Error ("field '" ^ k ^ "' must be a string")
  | None -> Error ("missing field '" ^ k ^ "'")

let opt_str fs k ~default =
  match List.assoc_opt k fs with
  | None | Some Http_json.JNull -> Ok default
  | Some (Http_json.JString s) -> Ok s
  | Some _ -> Error ("field '" ^ k ^ "' must be a string")

let req_i64 fs k =
  match List.assoc_opt k fs with
  | Some (Http_json.JInt n) -> Ok n
  | Some _ -> Error ("field '" ^ k ^ "' must be an integer")
  | None -> Error ("missing field '" ^ k ^ "'")

let opt_i64 fs k =
  match List.assoc_opt k fs with
  | None | Some Http_json.JNull -> Ok None
  | Some (Http_json.JInt n) -> Ok (Some n)
  | Some _ -> Error ("field '" ^ k ^ "' must be an integer or null")

let opt_hex32 fs k =
  match List.assoc_opt k fs with
  | None | Some Http_json.JNull -> Ok 0l
  | Some (Http_json.JString s) ->
      Option.to_result ~none:("invalid hex int32 in '" ^ k ^ "'") (Int32.of_string_opt ("0x" ^ s))
  | Some _ -> Error ("field '" ^ k ^ "' must be a hex string")

let map_res f xs =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | x :: tl -> let* v = f x in loop (v :: acc) tl
  in
  loop [] xs

let decode_basis = function
  | Http_json.JObject fs ->
      let* lineage = req_str fs "lineage" in let* stream = req_str fs "stream" in
      let* epoch = req_i64 fs "epoch" in let* lsn = req_i64 fs "lsn" in
      Ok { Frame.lineage; stream; epoch; lsn }
  | _ -> Error "basis cursor must be an object"

let decode_ref = function
  | Http_json.JObject fs ->
      let* edge_kind = req_str fs "edge_kind" in let* target_stream = req_str fs "target_stream" in
      let* target_type = req_str fs "target_type" in let* target_key = req_str fs "target_key" in
      let* target_rev = opt_i64 fs "target_rev" in
      Ok { Frame.edge_kind; target_stream; target_type; target_key; target_rev }
  | _ -> Error "ref edge must be an object"

let decode_kind fs =
  let* k = req_str fs "kind" in
  match String.lowercase_ascii k with
  | "live" -> Ok Frame.Live
  | "tombstone" -> Ok Frame.Tombstone
  | "retract" -> let* target = req_i64 fs "retract_lsn" in Ok (Frame.Retract target)
  | "omitted" -> (
      match List.assoc_opt "omitted" fs with
      | Some (Http_json.JObject om) ->
          let* sz = req_i64 om "size" in let* digest_hex = req_str om "digest_hex" in
          let* reason = req_str om "reason" in
          Ok (Frame.Omitted { size = Int64.to_int sz; digest_hex; reason })
      | _ -> Error "missing 'omitted' metadata object")
  | other -> Error ("unknown frame kind '" ^ other ^ "'")

let decode_opt_arr fs name dec =
  match List.assoc_opt name fs with
  | None | Some Http_json.JNull -> Ok []
  | Some (Http_json.JArray xs) -> map_res dec xs
  | Some _ -> Error ("field '" ^ name ^ "' must be an array")

let decode_frame = function
  | Http_json.JObject fs ->
      let* lineage = req_str fs "lineage" in let* stream = req_str fs "stream" in
      let* epoch = req_i64 fs "epoch" in let* lsn = req_i64 fs "lsn" in
      let* request_id = opt_str fs "request_id" ~default:"" in let* prev_key_lsn = opt_i64 fs "prev_key_lsn" in
      let* rev = req_i64 fs "rev" in let* commit_ts_ms = req_i64 fs "commit_ts_ms" in
      let* valid_from_ms = req_i64 fs "valid_from_ms" in let* valid_to_ms = opt_i64 fs "valid_to_ms" in
      let* entity_type = req_str fs "entity_type" in let* key = req_str fs "key" in
      let* kind = decode_kind fs in let* payload = req_str fs "payload" in
      let* schema = opt_str fs "schema" ~default:"" in let* author = opt_str fs "author" ~default:"" in
      let* basis = decode_opt_arr fs "basis" decode_basis in
      let* refs = decode_opt_arr fs "refs" decode_ref in
      let* format =
        match List.assoc_opt "format" fs with
        | None | Some (Http_json.JInt 2L) -> Ok Frame.Current
        | Some (Http_json.JInt 1L) -> Ok Frame.Legacy_v1
        | Some _ -> Error "invalid 'format' field"
      in
      let* header_crc = opt_hex32 fs "header_crc" in let* payload_crc = opt_hex32 fs "payload_crc" in
      let* prev_frame_crc = opt_hex32 fs "prev_frame_crc" in let* chain_crc = opt_hex32 fs "chain_crc" in
      Ok { Frame.format; lineage; stream; epoch; lsn; request_id; prev_key_lsn;
           rev; commit_ts_ms; valid_from_ms; valid_to_ms; entity_type; key;
           kind; schema; author; basis; refs; payload; header_crc; payload_crc;
           prev_frame_crc; chain_crc }
  | _ -> Error "frame entry must be a JSON object"

let parse_replay_json raw =
  let* j = Http_json.Json_parser.parse raw in
  match j with
  | Http_json.JObject fs ->
      let* committed_lsn = req_i64 fs "committed_lsn" in
      let* top_lin =
        match List.assoc_opt "lineage" fs with
        | None -> Ok None
        | Some (Http_json.JString s) -> Ok (Some s)
        | Some _ -> Error "field 'lineage' must be a string"
      in
      let* raw_frames =
        match List.assoc_opt "frames" fs with
        | Some (Http_json.JArray xs) -> Ok xs
        | Some _ -> Error "field 'frames' must be an array"
        | None -> Error "missing field 'frames'"
      in
      let* frames = map_res decode_frame raw_frames in
      let* () =
        match top_lin with
        | None -> Ok ()
        | Some lin ->
            List.fold_left
              (fun acc (f : Frame.t) ->
                let* () = acc in
                if f.lineage = lin then Ok ()
                else Error (Printf.sprintf "replay lineage mismatch: top=%s frame=%s" lin f.lineage))
              (Ok ()) frames
      in
      Ok (frames, committed_lsn)
  | _ -> Error "/v1/replay response must be a JSON object"

let rec write_all fd buf ofs len =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd buf ofs len

let rec fsync_fd fd =
  try Unix.fsync fd with Unix.Unix_error (Unix.EINTR, _, _) -> fsync_fd fd

let fsync_dir dir =
  let fd = Unix.openfile dir [ Unix.O_RDONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> fsync_fd fd)

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then Ok ()
  else
    match Unix.stat dir with
    | st when st.Unix.st_kind = Unix.S_DIR -> Ok ()
    | _ -> Error (Printf.sprintf "not a directory: %s" dir)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> (
        let parent = Filename.dirname dir in
        let* () = if parent = dir then Ok () else mkdir_p parent in
        try Unix.mkdir dir 0o755; fsync_dir parent; Ok ()
        with Unix.Unix_error (Unix.EEXIST, _, _) -> Ok ()
           | Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message e)))
    | exception Unix.Unix_error (e, fn, _) -> Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message e))

let tmp_seq = ref 0

let atomic_write ~path content =
  let dir = Filename.dirname path in
  let* () = mkdir_p dir in
  incr tmp_seq;
  let tmp = Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ()) !tmp_seq in
  try
    let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
    let closed = ref false in
    let cleanup () =
      if not !closed then (closed := true; try Unix.close fd with Unix.Unix_error _ -> ());
      try Unix.unlink tmp with Unix.Unix_error _ -> ()
    in
    try
      write_all fd (Bytes.unsafe_of_string content) 0 (String.length content);
      fsync_fd fd; closed := true; Unix.close fd;
      Unix.rename tmp path; fsync_dir dir; Ok ()
    with exn -> cleanup (); raise exn
  with Unix.Unix_error (e, fn, _) ->
    Error (Printf.sprintf "atomic_write(%s): %s: %s" path fn (Unix.error_message e))
