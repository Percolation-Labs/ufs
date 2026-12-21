let string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 32 || Char.code c >= 127 ->
          Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let obj fields =
  "{"
  ^ String.concat "," (List.map (fun (k, v) -> string k ^ ":" ^ v) fields)
  ^ "}"

let num = Int64.to_string
let opt = function None -> "null" | Some n -> num n

let hex s =
  String.to_seq s
  |> Seq.map (fun c -> Printf.sprintf "%02x" (Char.code c))
  |> List.of_seq |> String.concat ""

let edge (e : Frame.ref_edge) =
  obj
    [
      ("edge_kind", string e.edge_kind);
      ("target_stream", string e.target_stream);
      ("target_type", string e.target_type);
      ("target_key", string e.target_key);
      ("target_rev", opt e.target_rev);
    ]

let kind = function
  | Frame.Live -> [ ("kind", string "live") ]
  | Frame.Tombstone -> [ ("kind", string "tombstone") ]
  | Frame.Retract n -> [ ("kind", string "retract"); ("retract_lsn", num n) ]
  | Frame.Omitted { size; digest_hex; reason } ->
      [
        ("kind", string "omitted");
        ( "omitted",
          obj
            [
              ("size", string_of_int size);
              ("digest_hex", string digest_hex);
              ("reason", string reason);
            ] );
      ]

let cursor (c : Frame.cursor) =
  obj
    [
      ("lineage", string c.lineage);
      ("stream", string c.stream);
      ("epoch", num c.epoch);
      ("lsn", num c.lsn);
    ]

let encode (f : Frame.t) =
  obj
    ([
       ("lineage", string f.lineage);
       ("stream", string f.stream);
       ("epoch", num f.epoch);
       ("lsn", num f.lsn);
       ("request_id", string f.request_id);
       ("prev_key_lsn", opt f.prev_key_lsn);
       ("rev", num f.rev);
       ("commit_ts_ms", num f.commit_ts_ms);
       ("valid_from_ms", num f.valid_from_ms);
       ("valid_to_ms", opt f.valid_to_ms);
       ("entity_type", string f.entity_type);
       ("key", string f.key);
       ("format", match f.format with Frame.Legacy_v1 -> "1" | Frame.Current -> "2");
       ("schema", string f.schema);
       ("author", string f.author);
       ("basis", "[" ^ String.concat "," (List.map cursor f.basis) ^ "]");
       ("refs", "[" ^ String.concat "," (List.map edge f.refs) ^ "]");
       ("payload", string f.payload);
       ("record_hex", string (hex (Frame.encode_record f)));
     ]
    @ kind f.kind
    @ List.map
        (fun (k, v) -> (k, string (Printf.sprintf "%08lx" v)))
        [
          ("header_crc", f.header_crc);
          ("payload_crc", f.payload_crc);
          ("prev_frame_crc", f.prev_frame_crc);
          ("chain_crc", f.chain_crc);
        ])
