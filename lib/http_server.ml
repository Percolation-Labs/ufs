type request = {
  meth : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = {
  status : int;
  reason : string;
  content_type : string;
  body : string;
}

type backend = {
  append : Disk_store.append_input -> Disk_store.append_outcome;
  append_batch : Disk_store.append_input list -> Disk_store.append_outcome list;
  verify : unit -> (int * int64 * string, string) result;
}

let local_backend store = {
  append = Disk_store.append store;
  append_batch = Disk_store.append_batch store;
  verify = (fun () -> Disk_store.verify_disk store);
}

let max_header_bytes = 65536
let max_body_bytes = 16 * 1024 * 1024

let now_ms () = Int64.of_float (Unix.gettimeofday () *. 1000.0)

let req_seq = ref 0

let next_request_id () =
  incr req_seq;
  Printf.sprintf "req-%Ld-%d" (now_ms ()) !req_seq

(* ------------------------------------------------------------------------- *)
(* Compact, standards-compliant recursive-descent JSON parser and emitter    *)
(* ------------------------------------------------------------------------- *)

type json =
  | JNull
  | JBool of bool
  | JInt of int64
  | JFloat of float
  | JString of string
  | JArray of json list
  | JObject of (string * json) list

let json_escape_into buf s =
  Buffer.add_char buf '"';
  let len = String.length s in
  for i = 0 to len - 1 do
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

let rec write_json buf = function
  | JNull -> Buffer.add_string buf "null"
  | JBool true -> Buffer.add_string buf "true"
  | JBool false -> Buffer.add_string buf "false"
  | JInt n -> Buffer.add_string buf (Int64.to_string n)
  | JFloat f ->
      if Float.is_nan f || Float.is_infinite f then Buffer.add_string buf "null"
      else
        let s = Printf.sprintf "%.15g" f in
        Buffer.add_string buf s
  | JString s -> json_escape_into buf s
  | JArray items ->
      Buffer.add_char buf '[';
      List.iteri
        (fun idx item ->
          if idx > 0 then Buffer.add_char buf ',';
          write_json buf item)
        items;
      Buffer.add_char buf ']'
  | JObject pairs ->
      Buffer.add_char buf '{';
      List.iteri
        (fun idx (k, v) ->
          if idx > 0 then Buffer.add_char buf ',';
          json_escape_into buf k;
          Buffer.add_char buf ':';
          write_json buf v)
        pairs;
      Buffer.add_char buf '}'

let json_to_string j =
  let buf = Buffer.create 256 in
  write_json buf j;
  Buffer.contents buf

module Json_parser = struct
  exception Parse_error of string

  type state = {
    src : string;
    len : int;
    mutable pos : int;
  }

  let fail st msg =
    raise (Parse_error (Printf.sprintf "JSON parse error at offset %d: %s" st.pos msg))

  let skip_ws st =
    while
      st.pos < st.len
      &&
      match st.src.[st.pos] with
      | ' ' | '\t' | '\r' | '\n' -> true
      | _ -> false
    do
      st.pos <- st.pos + 1
    done

  let hex_digit c =
    match c with
    | '0' .. '9' -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' -> Some (10 + Char.code c - Char.code 'a')
    | 'A' .. 'F' -> Some (10 + Char.code c - Char.code 'A')
    | _ -> None

  let read_hex4 st =
    if st.pos + 4 > st.len then fail st "incomplete \\uXXXX escape";
    let acc = ref 0 in
    for i = 0 to 3 do
      match hex_digit st.src.[st.pos + i] with
      | Some d -> acc := (!acc lsl 4) lor d
      | None -> fail st "invalid hex digit in \\uXXXX escape"
    done;
    st.pos <- st.pos + 4;
    !acc

  let add_utf8_codepoint buf cp =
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

  let parse_string st =
    if st.pos >= st.len || st.src.[st.pos] <> '"' then fail st "expected '\"'";
    st.pos <- st.pos + 1;
    let buf = Buffer.create 32 in
    let rec loop () =
      if st.pos >= st.len then fail st "unterminated string";
      let c = st.src.[st.pos] in
      st.pos <- st.pos + 1;
      match c with
      | '"' -> Buffer.contents buf
      | '\\' ->
          if st.pos >= st.len then fail st "unterminated escape";
          let esc = st.src.[st.pos] in
          st.pos <- st.pos + 1;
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
              let hi = read_hex4 st in
              if hi >= 0xD800 && hi <= 0xDBFF then (
                if
                  st.pos + 2 <= st.len
                  && st.src.[st.pos] = '\\'
                  && st.src.[st.pos + 1] = 'u'
                then (
                  st.pos <- st.pos + 2;
                  let lo = read_hex4 st in
                  if lo >= 0xDC00 && lo <= 0xDFFF then
                    let cp =
                      0x10000 + (((hi - 0xD800) lsl 10) lor (lo - 0xDC00))
                    in
                    add_utf8_codepoint buf cp
                  else fail st "invalid low surrogate in unicode escape")
                else fail st "missing low surrogate after high surrogate")
              else if hi >= 0xDC00 && hi <= 0xDFFF then
                fail st "unexpected unpaired low surrogate"
              else add_utf8_codepoint buf hi
          | _ -> fail st "invalid escape sequence");
          loop ()
      | _ when Char.code c < 0x20 -> fail st "unescaped control character in string"
      | _ ->
          Buffer.add_char buf c;
          loop ()
    in
    loop ()

  let expect_literal st lit value =
    let n = String.length lit in
    if st.pos + n <= st.len && String.sub st.src st.pos n = lit then (
      st.pos <- st.pos + n;
      value)
    else fail st ("expected " ^ lit)

  let is_digit = function '0' .. '9' -> true | _ -> false

  let parse_number st =
    let start = st.pos in
    if st.pos < st.len && st.src.[st.pos] = '-' then st.pos <- st.pos + 1;
    if st.pos >= st.len then fail st "expected digit";
    (match st.src.[st.pos] with
    | '0' -> st.pos <- st.pos + 1
    | '1' .. '9' ->
        while st.pos < st.len && is_digit st.src.[st.pos] do
          st.pos <- st.pos + 1
        done
    | _ -> fail st "invalid number");
    let is_float = ref false in
    if st.pos < st.len && st.src.[st.pos] = '.' then (
      is_float := true;
      st.pos <- st.pos + 1;
      if st.pos >= st.len || not (is_digit st.src.[st.pos]) then
        fail st "expected digit after decimal point";
      while st.pos < st.len && is_digit st.src.[st.pos] do
        st.pos <- st.pos + 1
      done);
    if st.pos < st.len && (st.src.[st.pos] = 'e' || st.src.[st.pos] = 'E') then (
      is_float := true;
      st.pos <- st.pos + 1;
      if st.pos < st.len && (st.src.[st.pos] = '+' || st.src.[st.pos] = '-') then
        st.pos <- st.pos + 1;
      if st.pos >= st.len || not (is_digit st.src.[st.pos]) then
        fail st "expected digit in exponent";
      while st.pos < st.len && is_digit st.src.[st.pos] do
        st.pos <- st.pos + 1
      done);
    let raw = String.sub st.src start (st.pos - start) in
    if not !is_float then
      match Int64.of_string_opt raw with
      | Some n -> JInt n
      | None -> (
          match Float.of_string_opt raw with
          | Some f -> JFloat f
          | None -> fail st "number out of range")
    else
      match Float.of_string_opt raw with
      | Some f -> JFloat f
      | None -> fail st "invalid floating-point number"

  let rec parse_value st =
    skip_ws st;
    if st.pos >= st.len then fail st "unexpected end of input";
    match st.src.[st.pos] with
    | 'n' -> expect_literal st "null" JNull
    | 't' -> expect_literal st "true" (JBool true)
    | 'f' -> expect_literal st "false" (JBool false)
    | '"' -> JString (parse_string st)
    | '[' -> parse_array st
    | '{' -> parse_object st
    | '-' | '0' .. '9' -> parse_number st
    | _ -> fail st "unexpected character"

  and parse_array st =
    st.pos <- st.pos + 1;
    skip_ws st;
    if st.pos < st.len && st.src.[st.pos] = ']' then (
      st.pos <- st.pos + 1;
      JArray [])
    else
      let rec loop acc =
        let v = parse_value st in
        skip_ws st;
        if st.pos >= st.len then fail st "unterminated array";
        match st.src.[st.pos] with
        | ',' ->
            st.pos <- st.pos + 1;
            loop (v :: acc)
        | ']' ->
            st.pos <- st.pos + 1;
            JArray (List.rev (v :: acc))
        | _ -> fail st "expected ',' or ']' in array"
      in
      loop []

  and parse_object st =
    st.pos <- st.pos + 1;
    skip_ws st;
    if st.pos < st.len && st.src.[st.pos] = '}' then (
      st.pos <- st.pos + 1;
      JObject [])
    else
      let rec loop acc =
        skip_ws st;
        let k = parse_string st in
        skip_ws st;
        if st.pos >= st.len || st.src.[st.pos] <> ':' then
          fail st "expected ':' after object key";
        st.pos <- st.pos + 1;
        let v = parse_value st in
        skip_ws st;
        if st.pos >= st.len then fail st "unterminated object";
        match st.src.[st.pos] with
        | ',' ->
            st.pos <- st.pos + 1;
            loop ((k, v) :: acc)
        | '}' ->
            st.pos <- st.pos + 1;
            JObject (List.rev ((k, v) :: acc))
        | _ -> fail st "expected ',' or '}' in object"
      in
      loop []

  let parse src =
    let st = { src; len = String.length src; pos = 0 } in
    try
      let v = parse_value st in
      skip_ws st;
      if st.pos <> st.len then
        Error (Printf.sprintf "JSON parse error at offset %d: trailing characters" st.pos)
      else Ok v
    with Parse_error msg -> Error msg
end

(* ------------------------------------------------------------------------- *)
(* JSON domain codecs                                                        *)
(* ------------------------------------------------------------------------- *)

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

(* ------------------------------------------------------------------------- *)
(* JSON input decoding                                                       *)
(* ------------------------------------------------------------------------- *)

let ( let* ) = Result.bind

let req_string fields name =
  match List.assoc_opt name fields with
  | Some (JString s) when s <> "" -> Ok s
  | Some (JString _) -> Error (Printf.sprintf "field '%s' must be non-empty" name)
  | Some _ -> Error (Printf.sprintf "field '%s' must be a string" name)
  | None -> Error (Printf.sprintf "missing required field '%s'" name)

let opt_string fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some (JString s) -> Ok (Some s)
  | Some _ -> Error (Printf.sprintf "field '%s' must be a string" name)

let parse_json_int64 name = function
  | JInt n -> Ok n
  | JFloat f when Float.is_finite f && Float.trunc f = f -> Ok (Int64.of_float f)
  | _ -> Error (Printf.sprintf "field '%s' must be an integer" name)

let opt_int64_field fields name =
  match List.assoc_opt name fields with
  | None | Some JNull -> Ok None
  | Some v ->
      let* n = parse_json_int64 name v in
      Ok (Some n)

let parse_ref_edge ~default_stream = function
  | JObject fields ->
      let* edge_kind = req_string fields "edge_kind" in
      let* target_stream_opt = opt_string fields "target_stream" in
      let target_stream =
        match target_stream_opt with
        | Some s when s <> "" -> s
        | _ -> default_stream
      in
      let* target_type = req_string fields "target_type" in
      let* target_key = req_string fields "target_key" in
      let* target_rev = opt_int64_field fields "target_rev" in
      Ok { Frame.edge_kind; target_stream; target_type; target_key; target_rev }
  | _ -> Error "each element in 'refs' must be a JSON object"

let parse_refs ~default_stream fields =
  match List.assoc_opt "refs" fields with
  | None | Some JNull -> Ok []
  | Some (JArray items) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | x :: xs ->
            let* edge = parse_ref_edge ~default_stream x in
            loop (edge :: acc) xs
      in
      loop [] items
  | Some _ -> Error "field 'refs' must be a JSON array"

let parse_cursor = function
  | JObject fields ->
      let* lineage = req_string fields "lineage" in
      let* stream = req_string fields "stream" in
      let* epoch = opt_int64_field fields "epoch" in
      let* lsn = opt_int64_field fields "lsn" in
      (match (epoch, lsn) with
      | Some epoch, Some lsn -> Ok { Frame.lineage; stream; epoch; lsn }
      | _ -> Error "each basis cursor needs integer 'epoch' and 'lsn'")
  | _ -> Error "each element in 'basis' must be a JSON object"

let parse_basis fields =
  match List.assoc_opt "basis" fields with
  | None | Some JNull -> Ok []
  | Some (JArray items) ->
      List.fold_right
        (fun item acc ->
          let* rest = acc in
          let* c = parse_cursor item in
          Ok (c :: rest))
        items (Ok [])
  | Some _ -> Error "field 'basis' must be a JSON array"

let parse_append_input ~default_stream ~now = function
  | JObject fields ->
      let* schema = req_string fields "schema" in
      let* author = req_string fields "author" in
      let* basis = parse_basis fields in
      let* entity_type = req_string fields "entity_type" in
      let* key = req_string fields "key" in
      let* request_id_opt = opt_string fields "request_id" in
      let request_id =
        match request_id_opt with
        | Some s when s <> "" -> s
        | _ -> next_request_id ()
      in
      let* commit_ts_opt = opt_int64_field fields "commit_ts_ms" in
      let commit_ts_ms = Option.value commit_ts_opt ~default:now in
      let* valid_from_opt = opt_int64_field fields "valid_from_ms" in
      let valid_from_ms = Option.value valid_from_opt ~default:commit_ts_ms in
      let* valid_to_ms = opt_int64_field fields "valid_to_ms" in
      let* kind_opt = opt_string fields "kind" in
      let* kind =
        match Option.map String.lowercase_ascii kind_opt with
        | None | Some "" | Some "live" -> Ok Frame.Live
        | Some "tombstone" -> Ok Frame.Tombstone
        | Some "retract" -> (
            let* retract_lsn = opt_int64_field fields "retract_lsn" in
            match retract_lsn with
            | Some target_lsn -> Ok (Frame.Retract target_lsn)
            | None -> Error "field 'retract_lsn' is required when kind is 'retract'")
        | Some other -> Error (Printf.sprintf "unsupported kind '%s'" other)
      in
      let payload =
        match List.assoc_opt "payload" fields with
        | None | Some JNull -> ""
        | Some (JString s) -> s
        | Some other -> json_to_string other
      in
      let* refs = parse_refs ~default_stream fields in
      Ok
        {
          Disk_store.request_id;
          commit_ts_ms;
          valid_from_ms;
          valid_to_ms;
          entity_type;
          key;
          kind;
          schema;
          author;
          basis;
          refs;
          payload;
        }
  | _ -> Error "append event must be a JSON object"

(* ------------------------------------------------------------------------- *)
(* URL decoding and HTTP response builders                                   *)
(* ------------------------------------------------------------------------- *)

let hex_val c =
  match c with
  | '0' .. '9' -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' -> Some (10 + Char.code c - Char.code 'a')
  | 'A' .. 'F' -> Some (10 + Char.code c - Char.code 'A')
  | _ -> None

let url_decode ~plus_as_space s =
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    let c = s.[!i] in
    if plus_as_space && c = '+' then (
      Buffer.add_char buf ' ';
      incr i)
    else if c = '%' && !i + 2 < len then
      match (hex_val s.[!i + 1], hex_val s.[!i + 2]) with
      | Some hi, Some lo ->
          Buffer.add_char buf (Char.chr ((hi lsl 4) lor lo));
          i := !i + 3
      | _ ->
          Buffer.add_char buf c;
          incr i
    else (
      Buffer.add_char buf c;
      incr i)
  done;
  Buffer.contents buf

let parse_query qs =
  if qs = "" then []
  else
    String.split_on_char '&' qs
    |> List.filter_map (fun part ->
           if part = "" then None
           else
             match String.index_opt part '=' with
             | None -> Some (url_decode ~plus_as_space:true part, "")
             | Some idx ->
                 let k = String.sub part 0 idx in
                 let v = String.sub part (idx + 1) (String.length part - idx - 1) in
                 Some
                   ( url_decode ~plus_as_space:true k,
                     url_decode ~plus_as_space:true v ))

let json_response ?(status = 200) ?(reason = "OK") j =
  {
    status;
    reason;
    content_type = "application/json; charset=utf-8";
    body = json_to_string j;
  }

let bad_request msg =
  json_response ~status:400 ~reason:"Bad Request"
    (JObject [ ("error", JString msg) ])

let method_not_allowed () =
  json_response ~status:405 ~reason:"Method Not Allowed"
    (JObject [ ("error", JString "method not allowed") ])

let not_found () =
  json_response ~status:404 ~reason:"Not Found"
    (JObject [ ("error", JString "not found") ])

let query_nonempty query name =
  match List.assoc_opt name query with
  | Some v when v <> "" -> Some v
  | _ -> None

let query_int64_opt query name =
  match query_nonempty query name with
  | None -> Ok None
  | Some raw -> (
      match Int64.of_string_opt raw with
      | Some n -> Ok (Some n)
      | None -> Error (Printf.sprintf "query parameter '%s' must be an int64" name))

let query_int_opt query name =
  match query_nonempty query name with
  | None -> Ok None
  | Some raw -> (
      match int_of_string_opt raw with
      | Some n when n >= 0 -> Ok (Some n)
      | _ ->
          Error
            (Printf.sprintf "query parameter '%s' must be a non-negative integer" name))

(* ------------------------------------------------------------------------- *)
(* Self-contained HTML Live Query Console (GET /)                            *)
(* ------------------------------------------------------------------------- *)

let console_html =
  {|<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1" />
  <title>Recollect v0 — Live Bitemporal Console</title>
  <style>
    :root {
      --bg: #FAF8F4;
      --paper: #FFFFFF;
      --paper-muted: #F3EFE7;
      --ink: #181614;
      --ink-muted: #5A554E;
      --accent: #A93F2A;
      --accent-dark: #87301E;
      --slate: #245160;
      --slate-dark: #1A3C48;
      --border: #DDD7CB;
      --mono: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
      --serif: Georgia, "Times New Roman", serif;
      --sans: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, Helvetica, Arial, sans-serif;
    }
    * { box-sizing: border-box; }
    body {
      margin: 0;
      background: var(--bg);
      color: var(--ink);
      font-family: var(--sans);
      line-height: 1.5;
    }
    header {
      border-bottom: 1px solid var(--border);
      background: var(--paper);
      padding: 20px 28px;
      display: flex;
      flex-wrap: wrap;
      align-items: baseline;
      justify-content: space-between;
      gap: 12px;
    }
    .brand {
      display: flex;
      align-items: baseline;
      gap: 14px;
    }
    h1 {
      margin: 0;
      font-family: var(--serif);
      font-weight: 600;
      font-size: 24px;
      letter-spacing: -0.01em;
    }
    .tag {
      font-family: var(--mono);
      font-size: 11px;
      text-transform: uppercase;
      letter-spacing: 0.08em;
      color: var(--accent);
      border: 1px solid var(--accent);
      padding: 2px 8px;
      border-radius: 2px;
    }
    .header-actions {
      display: flex;
      gap: 10px;
      align-items: center;
    }
    main {
      max-width: 1240px;
      margin: 0 auto;
      padding: 24px 28px 56px;
      display: grid;
      gap: 22px;
    }
    .stats-grid {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(160px, 1fr));
      gap: 12px;
    }
    .stat-card {
      background: var(--paper);
      border: 1px solid var(--border);
      padding: 12px 14px;
    }
    .stat-label {
      font-family: var(--mono);
      font-size: 10px;
      text-transform: uppercase;
      letter-spacing: 0.08em;
      color: var(--ink-muted);
    }
    .stat-value {
      font-family: var(--mono);
      font-size: 15px;
      font-weight: 600;
      color: var(--ink);
      margin-top: 4px;
      word-break: break-all;
    }
    .grid-2 {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(380px, 1fr));
      gap: 22px;
    }
    section.panel {
      background: var(--paper);
      border: 1px solid var(--border);
      padding: 18px 20px;
      display: flex;
      flex-direction: column;
      gap: 14px;
    }
    .panel-head {
      display: flex;
      justify-content: space-between;
      align-items: baseline;
      border-bottom: 1px solid var(--border);
      padding-bottom: 10px;
    }
    h2 {
      margin: 0;
      font-family: var(--serif);
      font-size: 18px;
      font-weight: 600;
    }
    .endpoint {
      font-family: var(--mono);
      font-size: 11px;
      color: var(--slate);
    }
    .form-grid {
      display: grid;
      grid-template-columns: repeat(2, minmax(0, 1fr));
      gap: 10px 12px;
    }
    .field {
      display: flex;
      flex-direction: column;
      gap: 4px;
    }
    .field.full { grid-column: 1 / -1; }
    label {
      font-family: var(--mono);
      font-size: 11px;
      color: var(--ink-muted);
      text-transform: uppercase;
      letter-spacing: 0.04em;
    }
    input, select, textarea {
      font-family: var(--mono);
      font-size: 13px;
      color: var(--ink);
      background: var(--bg);
      border: 1px solid var(--border);
      padding: 7px 9px;
      border-radius: 2px;
      width: 100%;
    }
    input:focus, select:focus, textarea:focus {
      outline: 2px solid var(--slate);
      outline-offset: -1px;
      background: var(--paper);
    }
    textarea { min-height: 68px; resize: vertical; }
    .btn-row {
      display: flex;
      flex-wrap: wrap;
      gap: 8px;
      align-items: center;
    }
    button {
      font-family: var(--mono);
      font-size: 12px;
      font-weight: 600;
      letter-spacing: 0.03em;
      padding: 8px 14px;
      border-radius: 2px;
      cursor: pointer;
      border: 1px solid var(--ink);
      background: var(--ink);
      color: var(--bg);
    }
    button:hover { opacity: 0.9; }
    button.accent {
      background: var(--accent);
      border-color: var(--accent);
      color: #FFFFFF;
    }
    button.accent:hover { background: var(--accent-dark); }
    button.slate {
      background: var(--slate);
      border-color: var(--slate);
      color: #FFFFFF;
    }
    button.slate:hover { background: var(--slate-dark); }
    button.ghost {
      background: transparent;
      color: var(--ink);
      border-color: var(--border);
    }
    button.ghost:hover { background: var(--paper-muted); }
    pre.out {
      margin: 0;
      background: var(--paper-muted);
      border: 1px solid var(--border);
      padding: 12px;
      font-family: var(--mono);
      font-size: 12px;
      line-height: 1.45;
      overflow-x: auto;
      max-height: 360px;
      white-space: pre-wrap;
      word-break: break-word;
    }
    table {
      width: 100%;
      border-collapse: collapse;
      font-family: var(--mono);
      font-size: 12px;
    }
    th, td {
      border: 1px solid var(--border);
      padding: 6px 8px;
      text-align: left;
      vertical-align: top;
    }
    th {
      background: var(--paper-muted);
      font-size: 11px;
      text-transform: uppercase;
      letter-spacing: 0.04em;
      color: var(--ink-muted);
    }
    .status-ok { color: var(--slate); font-weight: 600; }
    .status-err { color: var(--accent); font-weight: 600; }
    .meta-line {
      font-family: var(--mono);
      font-size: 12px;
      color: var(--ink-muted);
      word-break: break-all;
    }
  </style>
</head>
<body>
  <header>
    <div class="brand">
      <h1>Recollect</h1>
      <span class="tag">Bitemporal Ledger v0</span>
    </div>
    <div class="header-actions">
      <button class="ghost" type="button" onclick="loadHealth()">Refresh Health</button>
      <button class="slate" type="button" onclick="runVerify()">Verify Disk Segment</button>
    </div>
  </header>

  <main>
    <section class="panel">
      <div class="panel-head">
        <h2>Store Health &amp; Integrity</h2>
        <span class="endpoint">GET /health &middot; GET /v1/verify</span>
      </div>
      <div class="stats-grid" id="health-cards">
        <div class="stat-card"><div class="stat-label">Status</div><div class="stat-value" id="st-status">loading...</div></div>
        <div class="stat-card"><div class="stat-label">Stream</div><div class="stat-value" id="st-stream">-</div></div>
        <div class="stat-card"><div class="stat-label">Epoch</div><div class="stat-value" id="st-epoch">-</div></div>
        <div class="stat-card"><div class="stat-label">Committed LSN</div><div class="stat-value" id="st-lsn">-</div></div>
        <div class="stat-card"><div class="stat-label">Records</div><div class="stat-value" id="st-records">-</div></div>
        <div class="stat-card"><div class="stat-label">Disk Bytes</div><div class="stat-value" id="st-bytes">-</div></div>
        <div class="stat-card"><div class="stat-label">Truncated On Open</div><div class="stat-value" id="st-trunc">-</div></div>
      </div>
      <div class="meta-line" id="health-meta"></div>
      <pre class="out" id="verify-out">Click "Verify Disk Segment" to validate CRC32C framing, chained frame CRCs, monotonic LSNs, and BLAKE2b-256 digest directly from disk.</pre>
    </section>

    <div class="grid-2">
      <section class="panel">
        <div class="panel-head">
          <h2>Append Event</h2>
          <span class="endpoint">POST /v1/append</span>
        </div>
        <form id="append-form" onsubmit="submitAppend(event)">
          <div class="form-grid">
            <div class="field">
              <label for="a-reqid">Request ID</label>
              <input id="a-reqid" placeholder="auto-generated if empty" />
            </div>
            <div class="field">
              <label for="a-kind">Kind</label>
              <select id="a-kind">
                <option value="live">live</option>
                <option value="tombstone">tombstone</option>
                <option value="retract">retract</option>
              </select>
            </div>
            <div class="field">
              <label for="a-schema">Schema</label>
              <input id="a-schema" value="example.sensor.temp@1" required />
            </div>
            <div class="field">
              <label for="a-author">Author</label>
              <input id="a-author" value="console" required />
            </div>
            <div class="field">
              <label for="a-type">Entity Type</label>
              <input id="a-type" value="sensor.temp" required />
            </div>
            <div class="field">
              <label for="a-key">Key</label>
              <input id="a-key" value="node-1" required />
            </div>
            <div class="field">
              <label for="a-vfrom">Valid From (ms, opt)</label>
              <input id="a-vfrom" placeholder="default: commit_ts_ms" />
            </div>
            <div class="field">
              <label for="a-vto">Valid To (ms, opt)</label>
              <input id="a-vto" placeholder="open-ended" />
            </div>
            <div class="field">
              <label for="a-cts">Commit TS (ms, opt)</label>
              <input id="a-cts" placeholder="default: server now" />
            </div>
            <div class="field">
              <label for="a-rlsn">Retract LSN (for retract)</label>
              <input id="a-rlsn" placeholder="target lsn" />
            </div>
            <div class="field full">
              <label for="a-payload">Payload</label>
              <textarea id="a-payload">temp_c=42;status=nominal</textarea>
            </div>
            <div class="field full">
              <label for="a-refs">Causal Refs JSON Array (opt)</label>
              <input id="a-refs" placeholder='[{"edge_kind":"justified_by","target_type":"sensor.temp","target_key":"node-1","target_rev":1}]' />
            </div>
          </div>
          <div class="btn-row" style="margin-top: 12px;">
            <button class="accent" type="submit">Commit Record</button>
            <button class="ghost" type="button" onclick="fillNewReqId()">New Request ID</button>
          </div>
        </form>
        <pre class="out" id="append-out">Awaiting append submission.</pre>
      </section>

      <section class="panel">
        <div class="panel-head">
          <h2>Inspect Entity &amp; History</h2>
          <span class="endpoint">GET /v1/entity &middot; GET /v1/history</span>
        </div>
        <div class="form-grid">
          <div class="field">
            <label for="q-type">Entity Type</label>
            <input id="q-type" value="sensor.temp" />
          </div>
          <div class="field">
            <label for="q-key">Key</label>
            <input id="q-key" value="node-1" />
          </div>
          <div class="field">
            <label for="q-limit">History Limit</label>
            <input id="q-limit" value="25" />
          </div>
        </div>
        <div class="btn-row">
          <button class="slate" type="button" onclick="inspectEntity()">Lookup Latest</button>
          <button class="ghost" type="button" onclick="inspectHistory()">Walk History</button>
        </div>
        <pre class="out" id="entity-out">Enter an entity type and key to inspect current state or walk prev_key_lsn history.</pre>
      </section>
    </div>

    <section class="panel">
      <div class="panel-head">
        <h2>Bitemporal Reconstruction</h2>
        <span class="endpoint">GET /v1/reconstruct</span>
      </div>
      <div class="form-grid">
        <div class="field">
          <label for="r-known">Known At (LSN, opt)</label>
          <input id="r-known" placeholder="default: committed_lsn" />
        </div>
        <div class="field">
          <label for="r-valid">Valid At (ms, opt)</label>
          <input id="r-valid" placeholder="default: Int64.max_int" />
        </div>
        <div class="field">
          <label for="r-policy">Retraction Policy</label>
          <select id="r-policy">
            <option value="reappear">reappear</option>
            <option value="suppress">suppress</option>
          </select>
        </div>
      </div>
      <div class="btn-row">
        <button class="accent" type="button" onclick="runReconstruct()">Reconstruct Snapshot</button>
        <button class="ghost" type="button" onclick="runReplay()">Replay Log</button>
      </div>
      <div class="meta-line" id="reconstruct-meta"></div>
      <div id="reconstruct-table"></div>
      <pre class="out" id="reconstruct-out">Run reconstruction to inspect bitemporal rows, causal edges, and neutral evidence observations.</pre>
    </section>
  </main>

  <script>
    function esc(s) {
      return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
    }

    function fillNewReqId() {
      document.getElementById("a-reqid").value = "ui-" + Date.now() + "-" + Math.floor(Math.random() * 10000);
    }

    async function loadHealth() {
      try {
        const res = await fetch("/health");
        const data = await res.json();
        document.getElementById("st-status").textContent = data.status || "error";
        document.getElementById("st-stream").textContent = data.stream;
        document.getElementById("st-epoch").textContent = data.epoch;
        document.getElementById("st-lsn").textContent = data.committed_lsn;
        document.getElementById("st-records").textContent = data.record_count;
        document.getElementById("st-bytes").textContent = data.disk_bytes;
        document.getElementById("st-trunc").textContent = data.truncated_bytes_on_open;
        document.getElementById("health-meta").textContent =
          "lineage=" + data.lineage + " | segment=" + data.segment_path;
      } catch (err) {
        document.getElementById("st-status").textContent = "unreachable";
        document.getElementById("health-meta").textContent = String(err);
      }
    }

    async function runVerify() {
      const out = document.getElementById("verify-out");
      out.textContent = "Verifying on-disk segment...";
      try {
        const res = await fetch("/v1/verify");
        const data = await res.json();
        out.textContent = "HTTP " + res.status + "\n" + JSON.stringify(data, null, 2);
      } catch (err) {
        out.textContent = "Verify failed: " + String(err);
      }
    }

    async function submitAppend(ev) {
      ev.preventDefault();
      const out = document.getElementById("append-out");
      const reqId = document.getElementById("a-reqid").value.trim() || ("ui-" + Date.now() + "-" + Math.floor(Math.random() * 10000));
      const body = {
        request_id: reqId,
        schema: document.getElementById("a-schema").value.trim(),
        author: document.getElementById("a-author").value.trim(),
        entity_type: document.getElementById("a-type").value.trim(),
        key: document.getElementById("a-key").value.trim(),
        kind: document.getElementById("a-kind").value,
        payload: document.getElementById("a-payload").value
      };
      const vfrom = document.getElementById("a-vfrom").value.trim();
      const vto = document.getElementById("a-vto").value.trim();
      const cts = document.getElementById("a-cts").value.trim();
      const rlsn = document.getElementById("a-rlsn").value.trim();
      const refsRaw = document.getElementById("a-refs").value.trim();
      if (vfrom !== "") body.valid_from_ms = Number(vfrom);
      if (vto !== "") body.valid_to_ms = Number(vto);
      if (cts !== "") body.commit_ts_ms = Number(cts);
      if (rlsn !== "") body.retract_lsn = Number(rlsn);
      if (refsRaw !== "") {
        try { body.refs = JSON.parse(refsRaw); }
        catch (e) { out.textContent = "Invalid refs JSON: " + String(e); return; }
      }
      try {
        const res = await fetch("/v1/append", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify(body)
        });
        const data = await res.json();
        out.textContent = "HTTP " + res.status + "\n" + JSON.stringify(data, null, 2);
        await loadHealth();
      } catch (err) {
        out.textContent = "Append error: " + String(err);
      }
    }

    async function inspectEntity() {
      const t = document.getElementById("q-type").value.trim();
      const k = document.getElementById("q-key").value.trim();
      const out = document.getElementById("entity-out");
      try {
        const res = await fetch("/v1/entity?type=" + encodeURIComponent(t) + "&key=" + encodeURIComponent(k));
        const data = await res.json();
        out.textContent = "HTTP " + res.status + "\n" + JSON.stringify(data, null, 2);
      } catch (err) {
        out.textContent = "Lookup error: " + String(err);
      }
    }

    async function inspectHistory() {
      const t = document.getElementById("q-type").value.trim();
      const k = document.getElementById("q-key").value.trim();
      const lim = document.getElementById("q-limit").value.trim() || "25";
      const out = document.getElementById("entity-out");
      try {
        const res = await fetch("/v1/history?type=" + encodeURIComponent(t) + "&key=" + encodeURIComponent(k) + "&limit=" + encodeURIComponent(lim));
        const data = await res.json();
        out.textContent = "HTTP " + res.status + "\n" + JSON.stringify(data, null, 2);
      } catch (err) {
        out.textContent = "History error: " + String(err);
      }
    }

    async function runReconstruct() {
      const known = document.getElementById("r-known").value.trim();
      const valid = document.getElementById("r-valid").value.trim();
      const policy = document.getElementById("r-policy").value;
      const params = new URLSearchParams();
      if (known !== "") params.set("known_at", known);
      if (valid !== "") params.set("valid_at", valid);
      params.set("policy", policy);
      const out = document.getElementById("reconstruct-out");
      const meta = document.getElementById("reconstruct-meta");
      const tbl = document.getElementById("reconstruct-table");
      try {
        const res = await fetch("/v1/reconstruct?" + params.toString());
        const data = await res.json();
        out.textContent = "HTTP " + res.status + "\n" + JSON.stringify(data, null, 2);
        if (res.ok && Array.isArray(data.rows)) {
          meta.textContent =
            "projector=" + data.projector_version +
            " | known_at=" + data.known_at +
            " | valid_at=" + data.valid_at +
            " | rows=" + data.rows.length +
            " | edges=" + (data.edges ? data.edges.length : 0) +
            " | observations=" + (data.ref_observations ? data.ref_observations.length : 0) +
            " | hash=" + data.canonical_hash;
          if (data.rows.length === 0) {
            tbl.innerHTML = "";
          } else {
            let html = "<table><thead><tr><th>Type</th><th>Key</th><th>Rev</th><th>LSN</th><th>Valid Window</th><th>Payload</th></tr></thead><tbody>";
            for (const r of data.rows) {
              const win = r.valid_from_ms + " .. " + (r.valid_to_ms === null ? "inf" : r.valid_to_ms);
              html += "<tr><td>" + esc(r.entity_type) + "</td><td>" + esc(r.key) + "</td><td>" + esc(r.rev) + "</td><td>" + esc(r.lsn) + "</td><td>" + esc(win) + "</td><td>" + esc(r.payload) + "</td></tr>";
            }
            html += "</tbody></table>";
            tbl.innerHTML = html;
          }
        }
      } catch (err) {
        out.textContent = "Reconstruct error: " + String(err);
      }
    }

    async function runReplay() {
      const out = document.getElementById("reconstruct-out");
      document.getElementById("reconstruct-table").innerHTML = "";
      document.getElementById("reconstruct-meta").textContent = "Replay from after_lsn=0 (limit=200)";
      try {
        const res = await fetch("/v1/replay?after_lsn=0&limit=200");
        const data = await res.json();
        out.textContent = "HTTP " + res.status + "\n" + JSON.stringify(data, null, 2);
      } catch (err) {
        out.textContent = "Replay error: " + String(err);
      }
    }

    fillNewReqId();
    loadHealth();
  </script>
</body>
</html>
|}

(* ------------------------------------------------------------------------- *)
(* Endpoint handlers                                                         *)
(* ------------------------------------------------------------------------- *)

let handle_health store =
  let st = Disk_store.stats store in
  json_response
    (JObject
       [
         ("status", JString "ok");
         ("lineage", JString st.lineage);
         ("stream", JString st.stream);
         ("epoch", JInt st.epoch);
         ("committed_lsn", JInt st.committed_lsn);
         ("record_count", JInt (Int64.of_int st.record_count));
         ("disk_bytes", JInt (Int64.of_int st.disk_bytes));
         ("truncated_bytes_on_open", JInt (Int64.of_int st.truncated_bytes_on_open));
         ("segment_path", JString st.segment_path);
       ])

let handle_append backend store (req : request) =
  let st = Disk_store.stats store in
  let now = now_ms () in
  let parsed =
    let* j = Json_parser.parse req.body in
    parse_append_input ~default_stream:st.stream ~now j
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok input -> (
      match backend.append input with
      | Disk_store.Committed r ->
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("outcome", JString "committed");
                 ("request_id", JString input.request_id);
                 ("lineage", JString r.lineage);
                 ("stream", JString r.stream);
                 ("epoch", JInt r.epoch);
                 ("lsn", JInt r.lsn);
                 ("rev", JInt r.rev);
                 ("commit_ts_ms", JInt r.commit_ts_ms);
                 ("deduplicated", JBool r.deduplicated);
               ])
      | Disk_store.Rejected msg ->
          json_response ~status:409 ~reason:"Conflict"
            (JObject
               [ ("outcome", JString "rejected"); ("error", JString msg) ])
      | Disk_store.Unresolved { request_id; reason } ->
          json_response ~status:503 ~reason:"Service Unavailable"
            (JObject
               [
                 ("outcome", JString "unresolved");
                 ("request_id", JString request_id);
                 ("reason", JString reason);
               ]))

let handle_append_batch backend store (req : request) =
  let st = Disk_store.stats store in
  let now = now_ms () in
  let parsed =
    let* j = Json_parser.parse req.body in
    let* items =
      match j with
      | JArray arr -> Ok arr
      | JObject fields -> (
          match List.assoc_opt "events" fields with
          | Some (JArray arr) -> Ok arr
          | Some _ -> Error "field 'events' must be a JSON array"
          | None -> Error "batch body must be a JSON array or an object with 'events'")
      | _ -> Error "batch body must be a JSON array or an object with 'events'"
    in
    let rec parse_all idx acc = function
      | [] -> Ok (List.rev acc)
      | item :: rest -> (
          match parse_append_input ~default_stream:st.stream ~now item with
          | Ok ev -> parse_all (idx + 1) (ev :: acc) rest
          | Error msg ->
              Error (Printf.sprintf "event[%d]: %s" idx msg))
    in
    parse_all 0 [] items
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok inputs ->
      let t0 = Unix.gettimeofday () in
      let outcomes = backend.append_batch inputs in
      let elapsed_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
      let committed = ref 0 in
      let deduplicated = ref 0 in
      let rejected = ref 0 in
      let unresolved = ref 0 in
      List.iter
        (function
          | Disk_store.Committed r ->
              incr committed;
              if r.deduplicated then incr deduplicated
          | Disk_store.Rejected _ -> incr rejected
          | Disk_store.Unresolved _ -> incr unresolved)
        outcomes;
      let st_after = Disk_store.stats store in
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("count", JInt (Int64.of_int (List.length outcomes)));
             ("committed", JInt (Int64.of_int !committed));
             ("deduplicated", JInt (Int64.of_int !deduplicated));
             ("rejected", JInt (Int64.of_int !rejected));
             ("unresolved", JInt (Int64.of_int !unresolved));
             ("elapsed_ms", JFloat elapsed_ms);
             ("committed_lsn", JInt st_after.committed_lsn);
             ("disk_bytes", JInt (Int64.of_int st_after.disk_bytes));
           ])

let handle_entity store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some entity_type, Some key -> (
      let has_temporal =
        Option.is_some (query_nonempty req.query "known_at")
        || Option.is_some (query_nonempty req.query "valid_at")
        || Option.is_some (query_nonempty req.query "policy")
      in
      if not has_temporal then
        match Disk_store.get_key store ~entity_type ~key with
        | None ->
            json_response ~status:404 ~reason:"Not Found"
              (JObject [ ("found", JBool false) ])
        | Some frame ->
            json_response ~status:200 ~reason:"OK"
              (JObject (("found", JBool true) :: frame_fields frame))
      else
        let st = Disk_store.stats store in
        let parsed =
          let* known_opt = query_int64_opt req.query "known_at" in
          let* valid_opt = query_int64_opt req.query "valid_at" in
          let* retraction_policy =
            match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
            | None | Some "reappear" | Some "reappear_earlier" ->
                Ok Reconstruct.Reappear_earlier
            | Some "suppress" -> Ok Reconstruct.Suppress
            | Some other ->
                Error
                  (Printf.sprintf
                     "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
          in
          let known_at = Option.value known_opt ~default:st.committed_lsn in
          let valid_at = Option.value valid_opt ~default:Int64.max_int in
          Ok (known_at, valid_at, retraction_policy)
        in
        match parsed with
        | Error msg -> bad_request msg
        | Ok (known_at, valid_at, retraction_policy) -> (
            let frames = Disk_store.key_frames store ~entity_type ~key in
            let inspected = List.length frames in
            let snap =
              Reconstruct.reconstruct_at_time
                ~scope:(st.lineage, st.stream)
                ~known_at
                ~valid_at
                ~retraction_policy
                frames
            in
            match Reconstruct.find_row ~stream:st.stream ~entity_type ~key snap with
            | None ->
                json_response ~status:404 ~reason:"Not Found"
                  (JObject
                     [
                       ("found", JBool false);
                       ("mode", JString "bitemporal");
                       ("lineage", JString st.lineage);
                       ("projector_version", JString snap.projector_version);
                       ("known_at", JInt known_at);
                       ("valid_at", JInt valid_at);
                       ("frames_inspected", JInt (Int64.of_int inspected));
                     ])
            | Some row ->
                json_response ~status:200 ~reason:"OK"
                  (JObject
                     [
                       ("found", JBool true);
                       ("mode", JString "bitemporal");
                       ("lineage", JString st.lineage);
                       ("projector_version", JString snap.projector_version);
                       ("known_at", JInt known_at);
                       ("valid_at", JInt valid_at);
                       ("frames_inspected", JInt (Int64.of_int inspected));
                       ("row", rel_row_to_json row);
                     ])))
  | _ -> bad_request "query parameters 'type' and 'key' are required"

let handle_keys store (req : request) =
  let entity_type = query_nonempty req.query "type" in
  let prefix = query_nonempty req.query "prefix" in
  match query_int_opt req.query "limit" with
  | Error msg -> bad_request msg
  | Ok limit_opt ->
      let limit = Option.value limit_opt ~default:100 in
      let st = Disk_store.stats store in
      let keys = Disk_store.list_keys ?entity_type ?prefix ~limit store in
      let key_to_json (k : Disk_store.key_summary) =
        JObject
          [
            ("entity_type", JString k.entity_type);
            ("key", JString k.key);
            ("latest_rev", JInt k.latest_rev);
            ("latest_lsn", JInt k.latest_lsn);
          ]
      in
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("lineage", JString st.lineage);
             ("stream", JString st.stream);
             ("committed_lsn", JInt st.committed_lsn);
             ("count", JInt (Int64.of_int (List.length keys)));
             ("keys", JArray (List.map key_to_json keys));
           ])

let handle_history store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some entity_type, Some key -> (
      match query_int_opt req.query "limit" with
      | Error msg -> bad_request msg
      | Ok limit_opt ->
          let limit = Option.value limit_opt ~default:100 in
          let revs = Disk_store.history_walk store ~entity_type ~key ~limit in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("entity_type", JString entity_type);
                 ("key", JString key);
                 ("revisions", JArray (List.map frame_to_json revs));
               ]))
  | _ -> bad_request "query parameters 'type' and 'key' are required"

let handle_reconstruct store (req : request) =
  let st = Disk_store.stats store in
  let parsed =
    let* known_opt = query_int64_opt req.query "known_at" in
    let* valid_opt = query_int64_opt req.query "valid_at" in
    let* retraction_policy =
      match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
      | None | Some "reappear" | Some "reappear_earlier" ->
          Ok Reconstruct.Reappear_earlier
      | Some "suppress" -> Ok Reconstruct.Suppress
      | Some other ->
          Error
            (Printf.sprintf
               "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
    in
    let known_at = Option.value known_opt ~default:st.committed_lsn in
    let valid_at = Option.value valid_opt ~default:Int64.max_int in
    Ok (known_at, valid_at, retraction_policy)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (known_at, valid_at, retraction_policy) ->
      let frames = Disk_store.frames_at store ~valid_at in
      let snap =
        Reconstruct.reconstruct_at_time
          ~scope:(st.lineage, st.stream)
          ~known_at
          ~valid_at
          ~retraction_policy
          frames
      in
      json_response ~status:200 ~reason:"OK" (snapshot_to_json snap)

let handle_replay store (req : request) =
  let parsed =
    let* after_opt = query_int64_opt req.query "after_lsn" in
    let* limit_opt = query_int_opt req.query "limit" in
    Ok (Option.value after_opt ~default:0L, Option.value limit_opt ~default:1000)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (after_lsn, limit) ->
      let st = Disk_store.stats store in
      let frames = Disk_store.replay store ~after_lsn ~limit in
      let wants_ndjson =
        match Option.map String.lowercase_ascii (query_nonempty req.query "format") with
        | Some "ndjson" -> true
        | _ -> (
            match Option.map String.lowercase_ascii (query_nonempty req.query "follow") with
            | Some ("true" | "1") -> true
            | _ -> false)
      in
      if wants_ndjson then
        let body =
          frames
          |> List.map (fun f -> json_to_string (frame_to_json f) ^ "\n")
          |> String.concat ""
        in
        {
          status = 200;
          reason = "OK";
          content_type = "application/x-ndjson; charset=utf-8";
          body;
        }
      else
        json_response ~status:200 ~reason:"OK"
          (JObject
             [
               ("lineage", JString st.lineage);
               ("committed_lsn", JInt st.committed_lsn);
               ("frames", JArray (List.map frame_to_json frames));
             ])

let handle_index index store (req : request) =
  let st = Disk_store.stats store in
  let idx = Secondary_index_live.index index in
  match (query_nonempty req.query "field", query_nonempty req.query "value") with
  | None, None ->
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
  | Some field, Some value -> (
      let entity_type = query_nonempty req.query "type" in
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
  | _ -> bad_request "both 'field' and 'value' are required (or omit both for index stats)"

let handle_graph store (req : request) =
  match (query_nonempty req.query "type", query_nonempty req.query "key") with
  | Some start_type, Some start_key -> (
      let st = Disk_store.stats store in
      let parsed =
        let* known_opt = query_int64_opt req.query "known_at" in
        let* valid_opt = query_int64_opt req.query "valid_at" in
        let* depth_opt = query_int_opt req.query "depth" in
        let* retraction_policy =
          match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
          | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
          | Some "suppress" -> Ok Reconstruct.Suppress
          | Some other ->
              Error
                (Printf.sprintf "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
        in
        Ok
          ( Option.value known_opt ~default:st.committed_lsn,
            Option.value valid_opt ~default:Int64.max_int,
            Option.value depth_opt ~default:3,
            retraction_policy )
      in
      match parsed with
      | Error msg -> bad_request msg
      | Ok (known_at, valid_at, max_depth, retraction_policy) ->
          let snap =
            Reconstruct.reconstruct_at_time
              ~scope:(st.lineage, st.stream) ~known_at ~valid_at ~retraction_policy
              (Disk_store.frames_at store ~valid_at)
          in
          let edges = Reconstruct.reachable_subgraph snap ~start_type ~start_key ~max_depth in
          json_response ~status:200 ~reason:"OK"
            (JObject
               [
                 ("lineage", JString snap.lineage);
                 ("projector_version", JString snap.projector_version);
                 ("known_at", JInt known_at);
                 ("valid_at", JInt valid_at);
                 ("start_type", JString start_type);
                 ("start_key", JString start_key);
                 ("max_depth", JInt (Int64.of_int max_depth));
                 ("edge_count", JInt (Int64.of_int (List.length edges)));
                 ("edges", JArray (List.map graph_edge_to_json edges));
                 ( "ref_observations",
                   JArray (List.map ref_observation_to_json snap.ref_observations) );
               ]))
  | _ -> bad_request "query parameters 'type' and 'key' are required"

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

let handle_checkpoints_list store =
  let st = Disk_store.stats store in
  let dir = Filename.dirname st.segment_path in
  let ckpts = Checkpoint.list ~dir in
  json_response ~status:200 ~reason:"OK"
    (JObject
       [
         ("lineage", JString st.lineage);
         ("stream", JString st.stream);
         ("count", JInt (Int64.of_int (List.length ckpts)));
         ("checkpoints", JArray (List.map checkpoint_to_json ckpts));
       ])

let handle_checkpoint_save store (req : request) =
  let st = Disk_store.stats store in
  let dir = Filename.dirname st.segment_path in
  let parsed =
    let* valid_opt = query_int64_opt req.query "valid_at" in
    let* retraction_policy =
      match Option.map String.lowercase_ascii (query_nonempty req.query "policy") with
      | None | Some "reappear" | Some "reappear_earlier" -> Ok Reconstruct.Reappear_earlier
      | Some "suppress" -> Ok Reconstruct.Suppress
      | Some other ->
          Error (Printf.sprintf "invalid policy '%s' (expected 'reappear' or 'suppress')" other)
    in
    Ok (valid_opt, retraction_policy)
  in
  match parsed with
  | Error msg -> bad_request msg
  | Ok (valid_at, retraction_policy) -> (
      match Checkpoint.save ~dir ?valid_at ~retraction_policy store with
      | Error msg ->
          json_response ~status:500 ~reason:"Internal Server Error"
            (JObject [ ("error", JString msg) ])
      | Ok ckpt -> json_response ~status:201 ~reason:"Created" (checkpoint_to_json ckpt))

let handle_verify backend =
  match backend.verify () with
  | Ok (records, last_lsn, blake2b_256) ->
      json_response ~status:200 ~reason:"OK"
        (JObject
           [
             ("ok", JBool true);
             ("records", JInt (Int64.of_int records));
             ("last_lsn", JInt last_lsn);
             ("blake2b_256", JString blake2b_256);
           ])
  | Error msg ->
      json_response ~status:500 ~reason:"Internal Server Error"
        (JObject [ ("ok", JBool false); ("error", JString msg) ])

let handle_request ?backend ?index store (req : request) =
  let backend = Option.value backend ~default:(local_backend store) in
  let index = match index with
    | Some index -> index
    | None -> Secondary_index_live.create store
  in
  match (req.meth, req.path) with
  | "GET", "/" ->
      {
        status = 200;
        reason = "OK";
        content_type = "text/html; charset=utf-8";
        body = console_html;
      }
  | "GET", "/health" -> handle_health store
  | "POST", "/v1/append" -> handle_append backend store req
  | "POST", "/v1/append-batch" -> handle_append_batch backend store req
  | "GET", "/v1/entity" -> handle_entity store req
  | "GET", "/v1/keys" -> handle_keys store req
  | "GET", "/v1/index" -> handle_index index store req
  | "GET", "/v1/graph" -> handle_graph store req
  | "GET", "/v1/checkpoints" -> handle_checkpoints_list store
  | "POST", "/v1/checkpoint" -> handle_checkpoint_save store req
  | "GET", "/v1/history" -> handle_history store req
  | "GET", "/v1/reconstruct" -> handle_reconstruct store req
  | "GET", "/v1/replay" -> handle_replay store req
  | "GET", "/v1/verify" -> handle_verify backend
  | _, ("/" | "/health" | "/v1/append" | "/v1/append-batch" | "/v1/entity" | "/v1/keys"
       | "/v1/index" | "/v1/graph" | "/v1/checkpoints" | "/v1/checkpoint"
       | "/v1/history" | "/v1/reconstruct" | "/v1/replay" | "/v1/verify") ->
      method_not_allowed ()
  | _ -> not_found ()

(* ------------------------------------------------------------------------- *)
(* Raw TCP HTTP/1.1 I/O                                                      *)
(* ------------------------------------------------------------------------- *)

let rec write_all_bytes fd buf off len =
  if len <= 0 then ()
  else
    match Unix.write fd buf off len with
    | n when n > 0 -> write_all_bytes fd buf (off + n) (len - n)
    | _ -> ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        write_all_bytes fd buf off len

let write_all fd s =
  write_all_bytes fd (Bytes.unsafe_of_string s) 0 (String.length s)

let send_response fd (resp : response) =
  let header =
    Printf.sprintf
      "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n"
      resp.status resp.reason resp.content_type (String.length resp.body)
  in
  write_all fd header;
  if resp.body <> "" then write_all fd resp.body

let find_header_end s =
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

let rec read_once fd buf off len =
  match Unix.read fd buf off len with
  | n -> n
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_once fd buf off len

let read_exact fd dst start_off total_len =
  let pos = ref start_off in
  let rec loop () =
    if !pos >= total_len then Ok ()
    else
      let n = read_once fd dst !pos (total_len - !pos) in
      if n = 0 then Error "truncated HTTP request body"
      else (
        pos := !pos + n;
        loop ())
  in
  loop ()

let split_lines_crlf s =
  let len = String.length s in
  let rec loop start acc =
    if start > len then List.rev acc
    else
      let rec find_cr i =
        if i >= len then len
        else if s.[i] = '\r' && i + 1 < len && s.[i + 1] = '\n' then i
        else find_cr (i + 1)
      in
      let cr = find_cr start in
      let line = String.sub s start (cr - start) in
      if cr >= len then List.rev (line :: acc)
      else loop (cr + 2) (line :: acc)
  in
  loop 0 []

let parse_headers lines =
  List.filter_map
    (fun line ->
      match String.index_opt line ':' with
      | None -> None
      | Some idx ->
          let k = String.sub line 0 idx |> String.trim |> String.lowercase_ascii in
          let v =
            String.sub line (idx + 1) (String.length line - idx - 1) |> String.trim
          in
          Some (k, v))
    lines

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let hlen = String.length h in
  let nlen = String.length n in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

type read_result =
  | Empty_eof
  | Req of request
  | Protocol_error of int * string * string

let read_http_request fd =
  let hdr_buf = Buffer.create 4096 in
  let chunk = Bytes.create 8192 in
  let rec read_headers () =
    let s = Buffer.contents hdr_buf in
    match find_header_end s with
    | Some sep -> Ok (s, sep)
    | None ->
        if Buffer.length hdr_buf > max_header_bytes then
          Error (431, "Request Header Fields Too Large", "HTTP headers too large")
        else
          let n = read_once fd chunk 0 (Bytes.length chunk) in
          if n = 0 then
            if Buffer.length hdr_buf = 0 then Error (0, "", "")
            else Error (400, "Bad Request", "incomplete HTTP request headers")
          else (
            Buffer.add_subbytes hdr_buf chunk 0 n;
            read_headers ())
  in
  match read_headers () with
  | Error (0, _, _) -> Empty_eof
  | Error (code, reason, msg) -> Protocol_error (code, reason, msg)
  | Ok (raw, sep) -> (
      let header_part = String.sub raw 0 sep in
      let body_prefix_off = sep + 4 in
      let body_prefix_len = String.length raw - body_prefix_off in
      let lines = split_lines_crlf header_part in
      match lines with
      | [] -> Protocol_error (400, "Bad Request", "empty HTTP request")
      | req_line :: hdr_lines -> (
          match String.split_on_char ' ' req_line with
          | [ meth; target; _version ] when meth <> "" && target <> "" -> (
              let headers = parse_headers hdr_lines in
              let cl_result =
                match List.assoc_opt "content-length" headers with
                | None -> Ok 0
                | Some v -> (
                    match int_of_string_opt v with
                    | Some n when n >= 0 && n <= max_body_bytes -> Ok n
                    | Some n when n > max_body_bytes ->
                        Error
                          ( 413,
                            "Payload Too Large",
                            Printf.sprintf "Content-Length %d exceeds 16 MiB limit" n
                          )
                    | _ -> Error (400, "Bad Request", "invalid Content-Length header")
                    )
              in
              match cl_result with
              | Error (code, reason, msg) -> Protocol_error (code, reason, msg)
              | Ok content_length -> (
                  let expects_continue =
                    match List.assoc_opt "expect" headers with
                    | Some v -> contains_ci v "100-continue"
                    | None -> false
                  in
                  if expects_continue && content_length > body_prefix_len then
                    write_all fd "HTTP/1.1 100 Continue\r\n\r\n";
                  let body_result =
                    if content_length = 0 then Ok ""
                    else if body_prefix_len >= content_length then
                      Ok (String.sub raw body_prefix_off content_length)
                    else
                      let body_bytes = Bytes.create content_length in
                      Bytes.blit_string raw body_prefix_off body_bytes 0
                        body_prefix_len;
                      match read_exact fd body_bytes body_prefix_len content_length with
                      | Ok () -> Ok (Bytes.unsafe_to_string body_bytes)
                      | Error msg -> Error msg
                  in
                  match body_result with
                  | Error msg -> Protocol_error (400, "Bad Request", msg)
                  | Ok body ->
                      let raw_path, raw_query =
                        match String.index_opt target '?' with
                        | None -> (target, "")
                        | Some q ->
                            ( String.sub target 0 q,
                              String.sub target (q + 1)
                                (String.length target - q - 1) )
                      in
                      let path = url_decode ~plus_as_space:false raw_path in
                      let query = parse_query raw_query in
                      Req { meth; path; query; headers; body }))
          | _ -> Protocol_error (400, "Bad Request", "malformed HTTP request line")))

let close_quietly fd =
  (try Unix.shutdown fd Unix.SHUTDOWN_SEND with Unix.Unix_error _ -> ());
  try Unix.close fd with Unix.Unix_error _ -> ()

let handle_client dispatch client_fd =
  Fun.protect
    ~finally:(fun () -> close_quietly client_fd)
    (fun () ->
      (try Unix.setsockopt_float client_fd Unix.SO_RCVTIMEO 30.0
       with Unix.Unix_error _ -> ());
      (try Unix.setsockopt_float client_fd Unix.SO_SNDTIMEO 30.0
       with Unix.Unix_error _ -> ());
      try
        match read_http_request client_fd with
        | Empty_eof -> ()
        | Protocol_error (status, reason, msg) ->
            send_response client_fd
              (json_response ~status ~reason (JObject [ ("error", JString msg) ]))
        | Req req ->
            let resp =
              try dispatch req
              with exn ->
                json_response ~status:500 ~reason:"Internal Server Error"
                  (JObject
                     [ ("error", JString (Printexc.to_string exn)) ])
            in
            send_response client_fd resp
      with
      | Unix.Unix_error ((Unix.EPIPE | Unix.ECONNRESET | Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) ->
          ()
      | exn ->
          (try
             send_response client_fd
               (json_response ~status:500 ~reason:"Internal Server Error"
                  (JObject [ ("error", JString (Printexc.to_string exn)) ]))
           with Unix.Unix_error _ -> ()))

let serve ?(host = "127.0.0.1") ?(stop = ref false) ?on_ready ?backend ~port store =
  let index = Secondary_index_live.create store in
  let dispatch = handle_request ?backend ~index store in
  let addr = Unix.inet_addr_of_string host in
  let server_fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close server_fd with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt server_fd Unix.SO_REUSEADDR true;
      Unix.bind server_fd (Unix.ADDR_INET (addr, port));
      Unix.listen server_fd 128;
      let bound_port =
        match Unix.getsockname server_fd with
        | Unix.ADDR_INET (_, p) -> p
        | Unix.ADDR_UNIX _ -> port
      in
      (match on_ready with Some f -> f bound_port | None -> ());
      let rec loop () =
        if !stop then ()
        else
          match Unix.select [ server_fd ] [] [] 0.5 with
          | [], _, _ -> loop ()
          | _ :: _, _, _ -> (
              match Unix.accept server_fd with
              | client_fd, _ ->
                  handle_client dispatch client_fd;
                  loop ()
              | exception
                  Unix.Unix_error
                    ((Unix.EINTR | Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.ECONNABORTED), _, _) ->
                  loop ())
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      in
      loop ())
