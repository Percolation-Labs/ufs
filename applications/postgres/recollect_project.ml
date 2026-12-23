open Recollect
open Recollect_postgres

(* Pure OCaml 5.5 + Unix PostgreSQL projector CLI.
   Connects to live recollectd (GET /health, GET /v1/reconstruct), generates
   reviewable PostgreSQL DDL + transactional idempotent UPSERT SQL into --out,
   optionally verifies canonical hash parity, and updates durable --cursor. *)

let ( let* ) = Result.bind

(* ------------------------------------------------------------------------- *)
(* Minimal recursive-descent JSON parser                                     *)
(* ------------------------------------------------------------------------- *)

type json =
  | JNull
  | JBool of bool
  | JInt of int64
  | JFloat of float
  | JString of string
  | JArray of json list
  | JObject of (string * json) list

module Json = struct
  exception Parse_error of string

  type st = {
    src : string;
    len : int;
    mutable pos : int;
  }

  let fail s msg =
    raise (Parse_error (Printf.sprintf "JSON offset %d: %s" s.pos msg))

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
    if s.pos + 4 > s.len then fail s "incomplete \\uXXXX escape";
    let acc = ref 0 in
    for i = 0 to 3 do
      match hex_digit s.src.[s.pos + i] with
      | Some d -> acc := (!acc lsl 4) lor d
      | None -> fail s "invalid hex digit"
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
    if s.pos >= s.len || s.src.[s.pos] <> '"' then fail s "expected '\"'";
    s.pos <- s.pos + 1;
    let buf = Buffer.create 32 in
    let rec loop () =
      if s.pos >= s.len then fail s "unterminated string";
      let c = s.src.[s.pos] in
      s.pos <- s.pos + 1;
      match c with
      | '"' -> Buffer.contents buf
      | '\\' ->
          if s.pos >= s.len then fail s "unterminated escape";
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
                  else fail s "invalid low surrogate")
                else fail s "missing low surrogate")
              else if hi >= 0xDC00 && hi <= 0xDFFF then
                fail s "unpaired low surrogate"
              else add_utf8 buf hi
          | _ -> fail s "invalid escape");
          loop ()
      | _ when Char.code c < 0x20 -> fail s "unescaped control char"
      | _ ->
          Buffer.add_char buf c;
          loop ()
    in
    loop ()

  let expect_lit s lit v =
    let n = String.length lit in
    if s.pos + n <= s.len && String.sub s.src s.pos n = lit then (
      s.pos <- s.pos + n;
      v)
    else fail s ("expected " ^ lit)

  let is_digit = function '0' .. '9' -> true | _ -> false

  let parse_number s =
    let start = s.pos in
    if s.pos < s.len && s.src.[s.pos] = '-' then s.pos <- s.pos + 1;
    if s.pos >= s.len then fail s "expected digit";
    (match s.src.[s.pos] with
    | '0' -> s.pos <- s.pos + 1
    | '1' .. '9' ->
        while s.pos < s.len && is_digit s.src.[s.pos] do
          s.pos <- s.pos + 1
        done
    | _ -> fail s "invalid number");
    let is_float = ref false in
    if s.pos < s.len && s.src.[s.pos] = '.' then (
      is_float := true;
      s.pos <- s.pos + 1;
      if s.pos >= s.len || not (is_digit s.src.[s.pos]) then
        fail s "expected digit after '.'";
      while s.pos < s.len && is_digit s.src.[s.pos] do
        s.pos <- s.pos + 1
      done);
    if s.pos < s.len && (s.src.[s.pos] = 'e' || s.src.[s.pos] = 'E') then (
      is_float := true;
      s.pos <- s.pos + 1;
      if s.pos < s.len && (s.src.[s.pos] = '+' || s.src.[s.pos] = '-') then
        s.pos <- s.pos + 1;
      if s.pos >= s.len || not (is_digit s.src.[s.pos]) then
        fail s "expected digit in exponent";
      while s.pos < s.len && is_digit s.src.[s.pos] do
        s.pos <- s.pos + 1
      done);
    let raw = String.sub s.src start (s.pos - start) in
    if not !is_float then
      match Int64.of_string_opt raw with
      | Some n -> JInt n
      | None -> (
          match Float.of_string_opt raw with
          | Some f -> JFloat f
          | None -> fail s "number out of range")
    else
      match Float.of_string_opt raw with
      | Some f -> JFloat f
      | None -> fail s "invalid float"

  let rec parse_val s =
    skip_ws s;
    if s.pos >= s.len then fail s "unexpected EOF";
    match s.src.[s.pos] with
    | 'n' -> expect_lit s "null" JNull
    | 't' -> expect_lit s "true" (JBool true)
    | 'f' -> expect_lit s "false" (JBool false)
    | '"' -> JString (parse_string s)
    | '[' -> parse_arr s
    | '{' -> parse_obj s
    | '-' | '0' .. '9' -> parse_number s
    | _ -> fail s "unexpected character"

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
        if s.pos >= s.len then fail s "unterminated array";
        match s.src.[s.pos] with
        | ',' ->
            s.pos <- s.pos + 1;
            loop (v :: acc)
        | ']' ->
            s.pos <- s.pos + 1;
            JArray (List.rev (v :: acc))
        | _ -> fail s "expected ',' or ']'"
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
        if s.pos >= s.len || s.src.[s.pos] <> ':' then fail s "expected ':'";
        s.pos <- s.pos + 1;
        let v = parse_val s in
        skip_ws s;
        if s.pos >= s.len then fail s "unterminated object";
        match s.src.[s.pos] with
        | ',' ->
            s.pos <- s.pos + 1;
            loop ((k, v) :: acc)
        | '}' ->
            s.pos <- s.pos + 1;
            JObject (List.rev ((k, v) :: acc))
        | _ -> fail s "expected ',' or '}'"
      in
      loop []

  let parse src =
    let s = { src; len = String.length src; pos = 0 } in
    try
      let v = parse_val s in
      skip_ws s;
      if s.pos <> s.len then Error "trailing characters after JSON value"
      else Ok v
    with Parse_error msg -> Error msg
end

(* ------------------------------------------------------------------------- *)
(* Raw TCP HTTP/1.1 client (Unix stdlib only)                                *)
(* ------------------------------------------------------------------------- *)

type parsed_url = {
  host : string;
  port : int;
  base_path : string;
}

let parse_http_url (url : string) : (parsed_url, string) result =
  let prefix = "http://" in
  if not (String.starts_with ~prefix url) then
    Error
      (Printf.sprintf "unsupported URL '%s' (expected http://host[:port])" url)
  else
    let rest =
      String.sub url (String.length prefix)
        (String.length url - String.length prefix)
    in
    let authority, raw_path =
      match String.index_opt rest '/' with
      | None -> (rest, "")
      | Some idx ->
          ( String.sub rest 0 idx,
            String.sub rest idx (String.length rest - idx) )
    in
    let base_path =
      let n = String.length raw_path in
      if n > 0 && raw_path.[n - 1] = '/' then String.sub raw_path 0 (n - 1)
      else raw_path
    in
    let host, port_res =
      match String.rindex_opt authority ':' with
      | None -> (authority, Ok 80)
      | Some idx -> (
          let h = String.sub authority 0 idx in
          let p_str =
            String.sub authority (idx + 1) (String.length authority - idx - 1)
          in
          match int_of_string_opt p_str with
          | Some p when p > 0 && p <= 65535 -> (h, Ok p)
          | _ -> (h, Error (Printf.sprintf "invalid port '%s'" p_str)))
    in
    let* port = port_res in
    if host = "" then Error "empty host in URL"
    else Ok { host; port; base_path }

let rec write_all_bytes fd buf ofs len =
  if len > 0 then
    match Unix.write fd buf ofs len with
    | 0 -> raise (Unix.Unix_error (Unix.EIO, "write", "short zero write"))
    | n -> write_all_bytes fd buf (ofs + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        write_all_bytes fd buf ofs len

let read_all_to_eof fd =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 8192 in
  let rec loop () =
    match Unix.read fd chunk 0 (Bytes.length chunk) with
    | 0 -> Buffer.contents buf
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        loop ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ()

let find_crlfcrlf s =
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if
      s.[i] = '\r'
      && s.[i + 1] = '\n'
      && s.[i + 2] = '\r'
      && s.[i + 3] = '\n'
    then Some i
    else loop (i + 1)
  in
  loop 0

let decode_chunked body =
  let len = String.length body in
  let out = Buffer.create len in
  let rec loop pos =
    if pos >= len then Error "truncated chunked body"
    else
      let rec find_crlf i =
        if i + 1 >= len then None
        else if body.[i] = '\r' && body.[i + 1] = '\n' then Some i
        else find_crlf (i + 1)
      in
      match find_crlf pos with
      | None -> Error "malformed chunk header"
      | Some cr -> (
          let size_line = String.sub body pos (cr - pos) |> String.trim in
          let size_hex =
            match String.index_opt size_line ';' with
            | None -> size_line
            | Some semi -> String.sub size_line 0 semi |> String.trim
          in
          match int_of_string_opt ("0x" ^ size_hex) with
          | None -> Error (Printf.sprintf "invalid chunk size '%s'" size_hex)
          | Some 0 -> Ok (Buffer.contents out)
          | Some n ->
              let data_start = cr + 2 in
              if data_start + n + 2 > len then Error "truncated chunk payload"
              else (
                Buffer.add_substring out body data_start n;
                loop (data_start + n + 2)))
  in
  loop 0

let resolve_inet_addr host =
  try Ok (Unix.inet_addr_of_string host)
  with Failure _ -> (
    let infos =
      Unix.getaddrinfo host "" [ Unix.AI_FAMILY Unix.PF_INET; Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
    in
    match infos with
    | { Unix.ai_addr = Unix.ADDR_INET (addr, _); _ } :: _ -> Ok addr
    | _ -> Error (Printf.sprintf "failed to resolve host '%s'" host))

let env_token () =
  let get k = match Sys.getenv_opt k with Some v when String.trim v <> "" -> Some v | _ -> None in
  match get "RECOLLECT_TOKEN" with
  | Some _ as t -> t
  | None -> ( match get "UF_RECOLLECT_TOKEN" with Some _ as t -> t | None -> get "UF_TOKEN" )

let auth_token : string option ref = ref (env_token ())

let http_get (u : parsed_url) (path_and_query : string) :
    (int * string, string) result =
  let* addr = resolve_inet_addr u.host in
  let target = u.base_path ^ path_and_query in
  try
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
      (fun () ->
        (try Unix.setsockopt_float fd Unix.SO_RCVTIMEO 30.0
         with Unix.Unix_error _ -> ());
        (try Unix.setsockopt_float fd Unix.SO_SNDTIMEO 30.0
         with Unix.Unix_error _ -> ());
        Unix.connect fd (Unix.ADDR_INET (addr, u.port));
        let auth =
          match !auth_token with
          | Some t when String.trim t <> "" -> "Authorization: Bearer " ^ t ^ "\r\n"
          | _ -> ""
        in
        let req =
          Printf.sprintf
            "GET %s HTTP/1.1\r\nHost: %s:%d\r\n%sAccept: \
             application/json\r\nConnection: close\r\n\r\n"
            target u.host u.port auth
        in
        write_all_bytes fd (Bytes.unsafe_of_string req) 0 (String.length req);
        let raw = read_all_to_eof fd in
        match find_crlfcrlf raw with
        | None -> Error "malformed HTTP response (missing header terminator)"
        | Some sep -> (
            let header_block = String.sub raw 0 sep in
            let raw_body =
              String.sub raw (sep + 4) (String.length raw - sep - 4)
            in
            let lines =
              String.split_on_char '\n' header_block
              |> List.map (fun l ->
                     let n = String.length l in
                     if n > 0 && l.[n - 1] = '\r' then String.sub l 0 (n - 1)
                     else l)
            in
            match lines with
            | [] -> Error "empty HTTP response"
            | status_line :: hdr_lines -> (
                let status_res =
                  match String.split_on_char ' ' status_line with
                  | _proto :: code_s :: _ -> (
                      match int_of_string_opt code_s with
                      | Some code -> Ok code
                      | None ->
                          Error
                            (Printf.sprintf "invalid HTTP status '%s'" code_s))
                  | _ -> Error "malformed HTTP status line"
                in
                let* status = status_res in
                let is_chunked =
                  List.exists
                    (fun line ->
                      match String.index_opt line ':' with
                      | None -> false
                      | Some idx ->
                          let k =
                            String.sub line 0 idx |> String.trim
                            |> String.lowercase_ascii
                          in
                          let v =
                            String.sub line (idx + 1)
                              (String.length line - idx - 1)
                            |> String.trim |> String.lowercase_ascii
                          in
                          k = "transfer-encoding" && v = "chunked")
                    hdr_lines
                in
                let* body =
                  if is_chunked then decode_chunked raw_body else Ok raw_body
                in
                Ok (status, body))))
  with Unix.Unix_error (err, fn, _) ->
    Error
      (Printf.sprintf "HTTP GET %s:%d%s failed (%s: %s)" u.host u.port target fn
         (Unix.error_message err))

(* ------------------------------------------------------------------------- *)
(* JSON decoding of /health and /v1/reconstruct responses                    *)
(* ------------------------------------------------------------------------- *)

let req_string fields name =
  match List.assoc_opt name fields with
  | Some (JString s) -> Ok s
  | Some _ -> Error (Printf.sprintf "field '%s' must be a string" name)
  | None -> Error (Printf.sprintf "missing field '%s'" name)

let req_int64 fields name =
  match List.assoc_opt name fields with
  | Some (JInt n) -> Ok n
  | Some _ -> Error (Printf.sprintf "field '%s' must be an integer" name)
  | None -> Error (Printf.sprintf "missing field '%s'" name)

let opt_int64 fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some (JInt n) -> Ok (Some n)
  | Some _ -> Error (Printf.sprintf "field '%s' must be an integer or null" name)

let req_array fields name =
  match List.assoc_opt name fields with
  | Some (JArray xs) -> Ok xs
  | Some _ -> Error (Printf.sprintf "field '%s' must be an array" name)
  | None -> Error (Printf.sprintf "missing field '%s'" name)

let decode_list f xs =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | h :: t ->
        let* v = f h in
        loop (v :: acc) t
  in
  loop [] xs

let decode_ref_edge = function
  | JObject fields ->
      let* edge_kind = req_string fields "edge_kind" in
      let* target_stream = req_string fields "target_stream" in
      let* target_type = req_string fields "target_type" in
      let* target_key = req_string fields "target_key" in
      let* target_rev = opt_int64 fields "target_rev" in
      Ok { Frame.edge_kind; target_stream; target_type; target_key; target_rev }
  | _ -> Error "ref edge must be an object"

let decode_kind fields =
  let* kind_s = req_string fields "kind" in
  match String.lowercase_ascii kind_s with
  | "live" -> Ok Frame.Live
  | "tombstone" -> Ok Frame.Tombstone
  | "retract" ->
      let* lsn = req_int64 fields "retract_lsn" in
      Ok (Frame.Retract lsn)
  | "omitted" -> (
      match List.assoc_opt "omitted" fields with
      | Some (JObject om) ->
          let* size64 = req_int64 om "size" in
          let* digest_hex = req_string om "digest_hex" in
          let* reason = req_string om "reason" in
          Ok
            (Frame.Omitted
               { size = Int64.to_int size64; digest_hex; reason })
      | _ -> Error "missing 'omitted' metadata object")
  | other -> Error (Printf.sprintf "unknown row kind '%s'" other)

let decode_cursor = function
  | JObject fields ->
      let* lineage = req_string fields "lineage" in
      let* stream = req_string fields "stream" in
      let* epoch = req_int64 fields "epoch" in
      let* lsn = req_int64 fields "lsn" in
      Ok { Frame.lineage; stream; epoch; lsn }
  | _ -> Error "basis cursor must be a JSON object"

let decode_row = function
  | JObject fields ->
      let* stream = req_string fields "stream" in
      let* entity_type = req_string fields "entity_type" in
      let* key = req_string fields "key" in
      let* epoch = req_int64 fields "epoch" in
      let* rev = req_int64 fields "rev" in
      let* lsn = req_int64 fields "lsn" in
      let* valid_from_ms = req_int64 fields "valid_from_ms" in
      let* valid_to_ms = opt_int64 fields "valid_to_ms" in
      let* kind = decode_kind fields in
      let* schema = req_string fields "schema" in
      let* author = req_string fields "author" in
      let* basis_json = req_array fields "basis" in
      let* basis = decode_list decode_cursor basis_json in
      let* payload = req_string fields "payload" in
      let* refs_json = req_array fields "refs" in
      let* refs = decode_list decode_ref_edge refs_json in
      Ok
        {
          Reconstruct.stream;
          entity_type;
          key;
          epoch;
          rev;
          lsn;
          valid_from_ms;
          valid_to_ms;
          kind;
          schema;
          author;
          basis;
          payload;
          refs;
        }
  | _ -> Error "row must be a JSON object"

let decode_graph_edge = function
  | JObject fields ->
      let* src_stream = req_string fields "src_stream" in
      let* src_type = req_string fields "src_type" in
      let* src_key = req_string fields "src_key" in
      let* src_rev = req_int64 fields "src_rev" in
      let* edge_kind = req_string fields "edge_kind" in
      let* dst_stream = req_string fields "dst_stream" in
      let* dst_type = req_string fields "dst_type" in
      let* dst_key = req_string fields "dst_key" in
      let* dst_rev = opt_int64 fields "dst_rev" in
      Ok
        {
          Reconstruct.src_stream;
          src_type;
          src_key;
          src_rev;
          edge_kind;
          dst_stream;
          dst_type;
          dst_key;
          dst_rev;
        }
  | _ -> Error "edge must be a JSON object"

let decode_observation = function
  | JObject fields ->
      let* source_stream = req_string fields "source_stream" in
      let* source_type = req_string fields "source_type" in
      let* source_key = req_string fields "source_key" in
      let* source_rev = req_int64 fields "source_rev" in
      let* edge_kind = req_string fields "edge_kind" in
      let* target_stream = req_string fields "target_stream" in
      let* target_type = req_string fields "target_type" in
      let* target_key = req_string fields "target_key" in
      let* status_s = req_string fields "status" in
      let* status =
        match status_s with
        | "changed" ->
            let* cited_rev = req_int64 fields "cited_rev" in
            let* current_rev = req_int64 fields "current_rev" in
            Ok (Reconstruct.Changed { cited_rev; current_rev })
        | "retracted" ->
            let* cited_lsn = req_int64 fields "cited_lsn" in
            Ok (Reconstruct.Retracted { cited_lsn })
        | "unavailable" -> Ok Reconstruct.Unavailable
        | "outside_coverage" -> Ok Reconstruct.Outside_coverage
        | other -> Error (Printf.sprintf "unknown observation status '%s'" other)
      in
      Ok
        {
          Reconstruct.source_stream;
          source_type;
          source_key;
          source_rev;
          edge_kind;
          target_stream;
          target_type;
          target_key;
          status;
        }
  | _ -> Error "reference observation must be a JSON object"

type health_info = {
  h_lineage : string;
  h_stream : string;
  h_committed_lsn : int64;
}

let decode_health raw =
  let* j = Json.parse raw in
  match j with
  | JObject fields ->
      let* status = req_string fields "status" in
      if status <> "ok" then
        Error (Printf.sprintf "unhealthy server status '%s'" status)
      else
        let* h_lineage = req_string fields "lineage" in
        let* h_stream = req_string fields "stream" in
        let* h_committed_lsn = req_int64 fields "committed_lsn" in
        Ok { h_lineage; h_stream; h_committed_lsn }
  | _ -> Error "/health response is not a JSON object"

let decode_snapshot raw =
  let* j = Json.parse raw in
  match j with
  | JObject fields ->
      let* lineage = req_string fields "lineage" in
      let* stream = req_string fields "stream" in
      let* projector_version = req_string fields "projector_version" in
      let* known_at = req_int64 fields "known_at" in
      let* valid_at = req_int64 fields "valid_at" in
      let* canonical_hash = req_string fields "canonical_hash" in
      let* rows_json = req_array fields "rows" in
      let* rows = decode_list decode_row rows_json in
      let* edges_json = req_array fields "edges" in
      let* edges = decode_list decode_graph_edge edges_json in
      let* obs_json = req_array fields "ref_observations" in
      let* ref_observations = decode_list decode_observation obs_json in
      Ok
        {
          Reconstruct.lineage;
          stream;
          projector_version;
          known_at;
          valid_at;
          segments_scanned = 0;
          segments_pruned = 0;
          rows;
          edges;
          ref_observations;
          canonical_hash;
        }
  | _ -> Error "/v1/reconstruct response is not a JSON object"

(* ------------------------------------------------------------------------- *)
(* Atomic SQL script write + snapshot hash verification                      *)
(* ------------------------------------------------------------------------- *)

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
        try
          Unix.mkdir dir 0o755;
          fsync_dir parent;
          Ok ()
        with
        | Unix.Unix_error (Unix.EEXIST, _, _) -> Ok ()
        | Unix.Unix_error (err, fn, _) ->
            Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err)))
    | exception Unix.Unix_error (err, fn, _) ->
        Error (Printf.sprintf "%s(%s): %s" fn dir (Unix.error_message err))

let atomic_write_sql ~path content =
  let dir = Filename.dirname path in
  let* () = mkdir_p dir in
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  try
    let fd =
      Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
    in
    let closed = ref false in
    let cleanup () =
      if not !closed then (
        closed := true;
        try Unix.close fd with Unix.Unix_error _ -> ());
      try Unix.unlink tmp with Unix.Unix_error _ -> ()
    in
    try
      write_all_bytes fd (Bytes.unsafe_of_string content) 0
        (String.length content);
      fsync_fd fd;
      closed := true;
      Unix.close fd;
      Unix.rename tmp path;
      fsync_dir dir;
      Ok ()
    with exn ->
      cleanup ();
      raise exn
  with Unix.Unix_error (err, fn, _) ->
    Error (Printf.sprintf "write %s failed (%s: %s)" path fn (Unix.error_message err))

let recompute_snapshot_hash ~retraction_policy snap =
  Reconstruct.recompute_hash ~retraction_policy snap

(* ------------------------------------------------------------------------- *)
(* Main CLI entry point                                                      *)
(* ------------------------------------------------------------------------- *)

let run ~url ~out ~known_at ~valid_at ~cursor ~verify ~policy_str =
  let* parsed_url = parse_http_url url in
  let* retraction_policy =
    match String.lowercase_ascii policy_str with
    | "reappear" | "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
    | "suppress" -> Ok Reconstruct.Suppress
    | other ->
        Error
          (Printf.sprintf
             "invalid --policy '%s' (expected reappear or suppress)" other)
  in
  let* health_status, health_body = http_get parsed_url "/health" in
  let* () =
    if health_status = 200 then Ok ()
    else
      Error
        (Printf.sprintf "GET /health returned HTTP %d: %s" health_status
           health_body)
  in
  let* health = decode_health health_body in
  let q_parts =
    let acc = ref [] in
    (match known_at with
    | Some k -> acc := Printf.sprintf "known_at=%Ld" k :: !acc
    | None -> ());
    (match valid_at with
    | Some v -> acc := Printf.sprintf "valid_at=%Ld" v :: !acc
    | None -> ());
    if policy_str <> "reappear" then
      acc := Printf.sprintf "policy=%s" policy_str :: !acc;
    List.rev !acc
  in
  let reconstruct_path =
    match q_parts with
    | [] -> "/v1/reconstruct"
    | qs -> "/v1/reconstruct?" ^ String.concat "&" qs
  in
  let* rec_status, rec_body = http_get parsed_url reconstruct_path in
  let* () =
    if rec_status = 200 then Ok ()
    else
      Error
        (Printf.sprintf "GET %s returned HTTP %d: %s" reconstruct_path
           rec_status rec_body)
  in
  let* snap = decode_snapshot rec_body in
  let* () =
    if snap.lineage = health.h_lineage then Ok ()
    else
      Error
        (Printf.sprintf "lineage mismatch between /health (%s) and /v1/reconstruct (%s)"
           health.h_lineage snap.lineage)
  in
  let* () =
    match cursor with
    | None -> Ok ()
    | Some cpath -> (
        match Pg_projector.load_cursor ~path:cpath with
        | Some (prev_lineage, _, _, _) when prev_lineage <> snap.lineage ->
            Error
              (Printf.sprintf
                 "cursor file %s belongs to lineage %s, refusing to mix with %s"
                 cpath prev_lineage snap.lineage)
        | _ -> Ok ())
  in
  let* verified_rows_hash =
    if not verify then Ok None
    else
      let computed_snap_hash =
        recompute_snapshot_hash ~retraction_policy snap
      in
      if computed_snap_hash <> snap.canonical_hash then
        Error
          (Printf.sprintf
             "wire snapshot hash mismatch: server=%s computed=%s"
             snap.canonical_hash computed_snap_hash)
      else
        let* row_hash =
          Pg_projector.verify_convergence ~source:snap
            ~projected_rows:snap.rows
        in
        Ok (Some row_hash)
  in
  let entity_types =
    snap.rows
    |> List.map (fun (r : Reconstruct.rel_row) -> r.entity_type)
    |> List.sort_uniq String.compare
  in
  let ddl = Pg_projector.generate_ddl ~stream:health.h_stream ~entity_types in
  let upserts = Pg_projector.generate_upsert_sql snap in
  let full_sql = ddl ^ "\n" ^ upserts in
  let* () = atomic_write_sql ~path:out full_sql in
  let* () =
    match cursor with
    | None -> Ok ()
    | Some cpath ->
        Pg_projector.save_cursor ~path:cpath ~lineage:snap.lineage
          ~stream:health.h_stream ~lsn:snap.known_at ~hash:snap.canonical_hash
  in
  Printf.printf
    "recollect_project: ok url=%s stream=%s lineage=%s committed_lsn=%Ld \
     known_at=%Ld valid_at=%Ld rows=%d entity_types=%d out=%s \
     canonical_hash=%s"
    url health.h_stream snap.lineage health.h_committed_lsn snap.known_at
    snap.valid_at (List.length snap.rows) (List.length entity_types) out
    snap.canonical_hash;
  (match verified_rows_hash with
  | Some h -> Printf.printf " verified=true rows_hash=%s" h
  | None -> ());
  (match cursor with Some c -> Printf.printf " cursor=%s" c | None -> ());
  print_newline ();
  Ok ()

let fetch_health parsed_url =
  let* status, body = http_get parsed_url "/health" in
  let* () =
    if status = 200 then Ok ()
    else Error (Printf.sprintf "GET /health returned HTTP %d: %s" status body)
  in
  decode_health body

let fetch_replay parsed_url ~after_lsn ~limit =
  let path = Printf.sprintf "/v1/replay?after_lsn=%Ld&limit=%d" after_lsn limit in
  let* status, body = http_get parsed_url path in
  let* () =
    if status = 200 then Ok ()
    else Error (Printf.sprintf "GET %s returned HTTP %d: %s" path status body)
  in
  Pg_feed.parse_replay_json body

let sink_batch ~sql_dir ~out (batch : Pg_feed.batch_sql) =
  if batch.sql = "" then Ok ()
  else
    let* () =
      match sql_dir with
      | None -> Ok ()
      | Some dir ->
          let* _ = Pg_feed.write_sql_dir_sink ~dir batch in
          Ok ()
    in
    let* () = if out = "" then Ok () else atomic_write_sql ~path:out batch.sql in
    if sql_dir = None && out = "" then (
      print_string batch.sql;
      flush stdout);
    Ok ()

let log_feed_status ~sql_dir ~out msg =
  if sql_dir = None && out = "" then Printf.eprintf "%s\n%!" msg
  else Printf.printf "%s\n%!" msg

let run_feed ~schema ~url ~out ~sql_dir ~feed_cursor ~limit ~poll_ms ~follow =
  if limit <= 0 then Error "--limit must be > 0"
  else if poll_ms < 0 then Error "--poll-ms must be >= 0"
  else
    let* parsed_url = parse_http_url url in
    let* health = fetch_health parsed_url in
    let* init_cursor =
      match feed_cursor with
      | None ->
          Ok (Pg_feed.empty_cursor ~lineage:health.h_lineage ~stream:health.h_stream ())
      | Some path -> (
          match Pg_feed.load_feed_cursor ~path with
          | None ->
              Ok (Pg_feed.empty_cursor ~lineage:health.h_lineage ~stream:health.h_stream ())
          | Some (c : Pg_feed.cursor) ->
              if c.lineage <> "" && c.lineage <> health.h_lineage then
                Error
                  (Printf.sprintf
                     "feed cursor %s belongs to lineage %s, refusing to mix with %s"
                     path c.lineage health.h_lineage)
              else if c.stream <> "" && c.stream <> health.h_stream then
                Error
                  (Printf.sprintf
                     "feed cursor %s belongs to stream %s, refusing to mix with %s"
                     path c.stream health.h_stream)
              else Ok c)
    in
    let stop = ref false in
    if follow then (
      let on_sig _ = stop := true in
      Sys.set_signal Sys.sigint (Sys.Signal_handle on_sig);
      Sys.set_signal Sys.sigterm (Sys.Signal_handle on_sig));
    let rec loop (cur : Pg_feed.cursor) =
      if !stop then Ok ()
      else
        let* frames, committed_lsn =
          fetch_replay parsed_url ~after_lsn:cur.last_lsn ~limit
        in
        let* batch = Pg_feed.generate_delta_sql ~schema ~cursor:cur ~frames () in
        let* () =
          if batch.frame_count = 0 then Ok ()
          else
            let* () = sink_batch ~sql_dir ~out batch in
            match feed_cursor with
            | None -> Ok ()
            | Some path -> Pg_feed.save_feed_cursor ~path batch.next_cursor
        in
        if batch.frame_count > 0 || not follow then
          log_feed_status ~sql_dir ~out
            (Printf.sprintf
               "recollect_project: feed ok url=%s schema=%s lineage=%s stream=%s \
                from_lsn=%Ld to_lsn=%Ld frames=%d committed_lsn=%Ld \
                applied_frames=%Ld"
               url schema batch.next_cursor.lineage batch.next_cursor.stream
               batch.from_lsn batch.to_lsn batch.frame_count committed_lsn
               batch.next_cursor.applied_frames);
        if (not follow) || !stop then Ok ()
        else (
          if batch.frame_count = 0 || batch.to_lsn >= committed_lsn then
            Unix.sleepf (float_of_int poll_ms /. 1000.0);
          loop batch.next_cursor)
    in
    loop init_cursor

let run_rebuild ~schema ~url ~out ~sql_dir ~feed_cursor ~limit =
  if limit <= 0 then Error "--limit must be > 0"
  else
    let* parsed_url = parse_http_url url in
    let* health = fetch_health parsed_url in
    let rec collect after_lsn acc =
      let* frames, _committed_lsn = fetch_replay parsed_url ~after_lsn ~limit in
      match frames with
      | [] -> Ok (List.rev acc)
      | _ ->
          let last = List.fold_left (fun _ (f : Frame.t) -> f.lsn) after_lsn frames in
          if last <= after_lsn then
            Error (Printf.sprintf "replay did not advance past lsn %Ld" after_lsn)
          else
            let acc' = List.rev_append frames acc in
            if List.length frames < limit then Ok (List.rev acc')
            else collect last acc'
    in
    let* all_frames = collect 0L [] in
    let* batch = Pg_feed.generate_rebuild_sql ~schema ~stream:health.h_stream ~frames:all_frames () in
    let* () = sink_batch ~sql_dir ~out batch in
    let* () =
      match feed_cursor with
      | None -> Ok ()
      | Some path -> Pg_feed.save_feed_cursor ~path batch.next_cursor
    in
    log_feed_status ~sql_dir ~out
      (Printf.sprintf
         "recollect_project: rebuild ok url=%s schema=%s lineage=%s stream=%s to_lsn=%Ld frames=%d"
         url schema batch.next_cursor.lineage batch.next_cursor.stream batch.to_lsn
         batch.frame_count);
    Ok ()

let () =
  let url =
    ref
      (match Sys.getenv_opt "UF_RECOLLECT_URL" with
      | Some u when String.trim u <> "" -> u
      | _ -> "http://127.0.0.1:7420")
  in
  let out = ref "" in
  let known_at = ref None in
  let valid_at = ref None in
  let cursor = ref None in
  let verify = ref false in
  let policy = ref "reappear" in
  let follow = ref false in
  let once = ref false in
  let rebuild = ref false in
  let poll_ms = ref 500 in
  let limit = ref 256 in
  let schema = ref "recollect" in
  let sql_dir = ref None in
  let feed_cursor = ref None in
  let set_i64 r s =
    match Int64.of_string_opt s with
    | Some v -> r := Some v
    | None -> raise (Arg.Bad (Printf.sprintf "expected int64, got '%s'" s))
  in
  let specs =
    [
      ("--url", Arg.Set_string url, "URL recollectd base URL (default: UF_RECOLLECT_URL or http://127.0.0.1:7420)");
      ("--token", Arg.String (fun s -> auth_token := Some s), "TOK Optional bearer token (default: RECOLLECT_TOKEN or UF_RECOLLECT_TOKEN)");
      ("--out", Arg.Set_string out, "PATH Output PostgreSQL SQL file (required in snapshot mode)");
      ("--known-at", Arg.String (set_i64 known_at), "LSN Optional known_at LSN");
      ("--valid-at", Arg.String (set_i64 valid_at), "TS Optional valid_at timestamp (ms)");
      ("--cursor", Arg.String (fun s -> cursor := Some s), "PATH Optional durable cursor JSON file");
      ("--checkpoint", Arg.String (fun s -> cursor := Some s), "PATH Alias for --cursor");
      ("--verify", Arg.Set verify, " Verify canonical BLAKE2B-256 hash parity");
      ("--policy", Arg.Set_string policy, "POLICY Retraction policy: reappear|suppress (default: reappear)");
      ("--follow", Arg.Set follow, " Continuously poll /v1/replay and emit transactional delta SQL");
      ("--once", Arg.Set once, " Fetch and emit one /v1/replay delta batch and exit");
      ("--rebuild", Arg.Set rebuild, " Emit a full transactional rebuild-from-0 SQL script");
      ("--schema", Arg.Set_string schema, "SCHEMA Target PostgreSQL schema for feed/rebuild (default: recollect)");
      ("--poll-ms", Arg.Set_int poll_ms, "MS Poll interval in milliseconds for --follow (default: 500)");
      ("--limit", Arg.Set_int limit, "N Max frames per /v1/replay batch (default: 256)");
      ("--sql-dir", Arg.String (fun s -> sql_dir := Some s), "DIR Directory sink writing batch-<from>-<to>.sql files");
      ("--feed-cursor", Arg.String (fun s -> feed_cursor := Some s), "PATH Atomic JSON feed cursor file");
    ]
  in
  let usage =
    "recollect_project --url http://127.0.0.1:7420 [--out <file.sql>] \
     [--follow | --once | --rebuild] [--schema recollect] [--sql-dir <dir>] [--feed-cursor <file>]"
  in
  Arg.parse specs
    (fun anon ->
      Printf.eprintf "unexpected positional argument: %s\n%!" anon;
      exit 2)
    usage;
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let mode_count =
    (if !follow then 1 else 0) + (if !once then 1 else 0) + (if !rebuild then 1 else 0)
  in
  if mode_count > 1 then (
    Printf.eprintf "recollect_project: --follow, --once, and --rebuild are mutually exclusive\n%!";
    exit 2);
  let res =
    if !rebuild then
      run_rebuild ~schema:!schema ~url:!url ~out:!out ~sql_dir:!sql_dir ~feed_cursor:!feed_cursor ~limit:!limit
    else if !follow || !once then
      run_feed ~schema:!schema ~url:!url ~out:!out ~sql_dir:!sql_dir ~feed_cursor:!feed_cursor
        ~limit:!limit ~poll_ms:!poll_ms ~follow:!follow
    else if !out = "" then (
      Printf.eprintf "recollect_project: --out <file.sql> is required\n%!";
      Arg.usage specs usage;
      exit 2)
    else
      run ~url:!url ~out:!out ~known_at:!known_at ~valid_at:!valid_at
        ~cursor:!cursor ~verify:!verify ~policy_str:!policy
  in
  match res with
  | Ok () -> ()
  | Error msg ->
      Printf.eprintf "recollect_project: error: %s\n%!" msg;
      exit 1
