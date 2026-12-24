(* Immutable bitemporal record frame with unambiguous canonical binary framing,
   chained CRCs and record provenance (UFS-PROV-1). *)

type cursor = {
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
}

type ref_edge = {
  edge_kind : string;
  target_stream : string;
  target_type : string;
  target_key : string;
  target_rev : int64 option;
}

type kind =
  | Live
  | Tombstone
  | Retract of int64
  | Omitted of { size : int; digest_hex : string; reason : string }

type format =
  | Legacy_v1
  | Current

type t = {
  format : format;
  lineage : string;
  stream : string;
  epoch : int64;
  lsn : int64;
  request_id : string;
  prev_key_lsn : int64 option;
  rev : int64;
  commit_ts_ms : int64;
  valid_from_ms : int64;
  valid_to_ms : int64 option;
  entity_type : string;
  key : string;
  kind : kind;
  schema : string;
  author : string;
  basis : cursor list;
  refs : ref_edge list;
  payload : string;
  header_crc : int32;
  payload_crc : int32;
  prev_frame_crc : int32;
  chain_crc : int32;
}

(* Canonical length-prefixed binary encoding primitives (big-endian). *)

let record_magic_v1 = "RCLF\x01"
let record_magic = "RCLF\x02"
let header_magic_v1 = "RCLH\x01"
let header_magic = "RCLH\x02"
let payload_magic = "RCLP\x02"

let put_u8 (buf : Buffer.t) (v : int) =
  Buffer.add_char buf (Char.chr (v land 0xFF))

let put_i32_be (buf : Buffer.t) (v : int32) =
  Buffer.add_int32_be buf v

let put_i64_be (buf : Buffer.t) (v : int64) =
  Buffer.add_int64_be buf v

let put_u32_len (buf : Buffer.t) (n : int) =
  if n < 0 || Int64.of_int n > 0xFFFFFFFFL then
    invalid_arg (Printf.sprintf "Frame: length out of u32 range: %d" n);
  Buffer.add_int32_be buf (Int32.of_int n)

let put_string (buf : Buffer.t) (s : string) =
  put_u32_len buf (String.length s);
  Buffer.add_string buf s

let put_opt_i64 (buf : Buffer.t) = function
  | None -> put_u8 buf 0
  | Some v ->
      put_u8 buf 1;
      put_i64_be buf v

let put_ref_edge (buf : Buffer.t) (r : ref_edge) =
  put_string buf r.edge_kind;
  put_string buf r.target_stream;
  put_string buf r.target_type;
  put_string buf r.target_key;
  put_opt_i64 buf r.target_rev

let put_cursor (buf : Buffer.t) (c : cursor) =
  put_string buf c.lineage;
  put_string buf c.stream;
  put_i64_be buf c.epoch;
  put_i64_be buf c.lsn

let put_basis (buf : Buffer.t) (basis : cursor list) =
  put_u32_len buf (List.length basis);
  List.iter (put_cursor buf) basis

(* Provenance follows [kind] in current frames and is absent in v1 frames. *)
let put_provenance (buf : Buffer.t) format ~schema ~author ~basis =
  match format with
  | Legacy_v1 -> ()
  | Current ->
      put_string buf schema;
      put_string buf author;
      put_basis buf basis

let put_refs (buf : Buffer.t) (refs : ref_edge list) =
  put_u32_len buf (List.length refs);
  List.iter (put_ref_edge buf) refs

let put_kind (buf : Buffer.t) = function
  | Live -> put_u8 buf 0
  | Tombstone -> put_u8 buf 1
  | Retract target_lsn ->
      put_u8 buf 2;
      put_i64_be buf target_lsn
  | Omitted { size; digest_hex; reason } ->
      put_u8 buf 3;
      put_i64_be buf (Int64.of_int size);
      put_string buf digest_hex;
      put_string buf reason

(* Bounds-checked binary reader. *)

type reader = {
  data : string;
  len : int;
  mutable pos : int;
}

let make_reader (data : string) : reader =
  { data; len = String.length data; pos = 0 }

let ( let* ) = Result.bind

let read_bytes_exact (r : reader) (n : int) : (string, string) result =
  if n < 0 || n > r.len - r.pos then
    Error (Printf.sprintf "truncated frame: needed %d bytes at offset %d (len %d)" n r.pos r.len)
  else
    let s = String.sub r.data r.pos n in
    r.pos <- r.pos + n;
    Ok s

let read_u8 (r : reader) : (int, string) result =
  if r.pos >= r.len then
    Error (Printf.sprintf "truncated frame: needed 1 byte at offset %d" r.pos)
  else
    let b = Char.code r.data.[r.pos] in
    r.pos <- r.pos + 1;
    Ok b

let read_i32_be (r : reader) : (int32, string) result =
  if 4 > r.len - r.pos then
    Error (Printf.sprintf "truncated frame: needed 4 bytes at offset %d" r.pos)
  else
    let v = String.get_int32_be r.data r.pos in
    r.pos <- r.pos + 4;
    Ok v

let read_i64_be (r : reader) : (int64, string) result =
  if 8 > r.len - r.pos then
    Error (Printf.sprintf "truncated frame: needed 8 bytes at offset %d" r.pos)
  else
    let v = String.get_int64_be r.data r.pos in
    r.pos <- r.pos + 8;
    Ok v

let read_u32_len (r : reader) : (int, string) result =
  let* raw = read_i32_be r in
  match Int32.unsigned_to_int raw with
  | None -> Error "u32 length overflows platform int"
  | Some n ->
      if n < 0 then Error "negative decoded length"
      else Ok n

let read_string (r : reader) : (string, string) result =
  let* n = read_u32_len r in
  read_bytes_exact r n

let read_opt_i64 (r : reader) : (int64 option, string) result =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok None
  | 1 ->
      let* v = read_i64_be r in
      Ok (Some v)
  | _ -> Error (Printf.sprintf "invalid option tag %d" tag)

let read_ref_edge (r : reader) : (ref_edge, string) result =
  let* edge_kind = read_string r in
  let* target_stream = read_string r in
  let* target_type = read_string r in
  let* target_key = read_string r in
  let* target_rev = read_opt_i64 r in
  Ok { edge_kind; target_stream; target_type; target_key; target_rev }

let read_refs (r : reader) : (ref_edge list, string) result =
  let* count = read_u32_len r in
  (* Guard against absurd allocation claims before looping: each ref_edge needs >= 17 bytes. *)
  if count > (r.len - r.pos) / 17 then
    Error (Printf.sprintf "invalid ref count %d for remaining %d bytes" count (r.len - r.pos))
  else
    let rec loop acc remaining =
      if remaining = 0 then Ok (List.rev acc)
      else
        let* edge = read_ref_edge r in
        loop (edge :: acc) (remaining - 1)
    in
    loop [] count

let read_cursor (r : reader) : (cursor, string) result =
  let* lineage = read_string r in
  let* stream = read_string r in
  let* epoch = read_i64_be r in
  let* lsn = read_i64_be r in
  Ok { lineage; stream; epoch; lsn }

let read_basis (r : reader) : (cursor list, string) result =
  let* count = read_u32_len r in
  (* Each cursor needs at least 24 bytes: two length prefixes and two i64s. *)
  if count > (r.len - r.pos) / 24 then
    Error (Printf.sprintf "invalid basis count %d for remaining %d bytes" count (r.len - r.pos))
  else
    let rec loop acc remaining =
      if remaining = 0 then Ok (List.rev acc)
      else
        let* c = read_cursor r in
        loop (c :: acc) (remaining - 1)
    in
    loop [] count

let read_provenance (r : reader) format =
  match format with
  | Legacy_v1 -> Ok ("", "", [])
  | Current ->
      let* schema = read_string r in
      let* author = read_string r in
      let* basis = read_basis r in
      Ok (schema, author, basis)

let read_kind (r : reader) : (kind, string) result =
  let* tag = read_u8 r in
  match tag with
  | 0 -> Ok Live
  | 1 -> Ok Tombstone
  | 2 ->
      let* target_lsn = read_i64_be r in
      Ok (Retract target_lsn)
  | 3 ->
      let* size64 = read_i64_be r in
      if size64 < 0L || size64 > Int64.of_int max_int then
        Error (Printf.sprintf "invalid omitted size %Ld" size64)
      else
        let* digest_hex = read_string r in
        let* reason = read_string r in
        Ok (Omitted { size = Int64.to_int size64; digest_hex; reason })
  | _ -> Error (Printf.sprintf "invalid kind tag %d" tag)

(* Public operations *)

let composite_key ~stream ~entity_type ~key : string =
  let sl = Int.to_string (String.length stream) in
  let el = Int.to_string (String.length entity_type) in
  let kl = Int.to_string (String.length key) in
  sl ^ ":" ^ stream ^ "/" ^ el ^ ":" ^ entity_type ^ "/" ^ kl ^ ":" ^ key

let payload_digest ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis
    ~refs ~payload : string =
  let buf = Buffer.create (64 + String.length payload) in
  Buffer.add_string buf payload_magic;
  put_i64_be buf valid_from_ms;
  put_opt_i64 buf valid_to_ms;
  put_string buf entity_type;
  put_string buf key;
  put_kind buf kind;
  put_provenance buf Current ~schema ~author ~basis;
  put_refs buf refs;
  put_string buf payload;
  Crc.blake2b_256_hex [ Buffer.contents buf ]

let provenance_error ~schema ~author ~basis =
  let bad_cursor (c : cursor) = c.lineage = "" || c.stream = "" || c.epoch < 0L || c.lsn < 0L in
  if schema = "" then Some "schema identity is required"
  else if author = "" then Some "author is required"
  else if List.exists bad_cursor basis then
    Some "basis cursors need lineage, stream and non-negative epoch and lsn"
  else None

let header_wire ~format ~lineage ~stream ~epoch ~lsn ~request_id ~prev_key_lsn ~rev
    ~commit_ts_ms ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis
    ~refs : string =
  let buf = Buffer.create 128 in
  Buffer.add_string buf (match format with Legacy_v1 -> header_magic_v1 | Current -> header_magic);
  put_string buf lineage;
  put_string buf stream;
  put_i64_be buf epoch;
  put_i64_be buf lsn;
  put_string buf request_id;
  put_opt_i64 buf prev_key_lsn;
  put_i64_be buf rev;
  put_i64_be buf commit_ts_ms;
  put_i64_be buf valid_from_ms;
  put_opt_i64 buf valid_to_ms;
  put_string buf entity_type;
  put_string buf key;
  put_kind buf kind;
  put_provenance buf format ~schema ~author ~basis;
  put_refs buf refs;
  Buffer.contents buf

let make ?(lineage = "default") ?(stream = "default") ~epoch ~lsn ?(request_id = "")
    ~prev_key_lsn ~rev ~commit_ts_ms ~valid_from_ms ?valid_to_ms ~entity_type ~key
    ?(kind = Live) ?(schema = "") ?(author = "") ?(basis = []) ?(refs = []) ~prev_frame_crc
    payload : t =
  let format = Current in
  let hwire =
    header_wire ~format ~lineage ~stream ~epoch ~lsn ~request_id ~prev_key_lsn ~rev
      ~commit_ts_ms ~valid_from_ms ~valid_to_ms ~entity_type ~key ~kind ~schema ~author ~basis
      ~refs
  in
  let header_crc = Crc.crc32c hwire in
  let payload_crc = Crc.crc32c payload in
  let chain_crc = Crc.chain ~prev_crc:prev_frame_crc ~header_crc ~payload_crc in
  {
    format;
    lineage;
    stream;
    epoch;
    lsn;
    request_id;
    prev_key_lsn;
    rev;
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
    header_crc;
    payload_crc;
    prev_frame_crc;
    chain_crc;
  }

let verify ~expected_prev_crc (f : t) : bool =
  let hwire =
    header_wire ~format:f.format ~lineage:f.lineage ~stream:f.stream ~epoch:f.epoch
      ~lsn:f.lsn ~request_id:f.request_id ~prev_key_lsn:f.prev_key_lsn ~rev:f.rev
      ~commit_ts_ms:f.commit_ts_ms ~valid_from_ms:f.valid_from_ms
      ~valid_to_ms:f.valid_to_ms ~entity_type:f.entity_type ~key:f.key ~kind:f.kind
      ~schema:f.schema ~author:f.author ~basis:f.basis ~refs:f.refs
  in
  let hcrc = Crc.crc32c hwire in
  let pcrc = Crc.crc32c f.payload in
  let ccrc = Crc.chain ~prev_crc:expected_prev_crc ~header_crc:hcrc ~payload_crc:pcrc in
  f.prev_frame_crc = expected_prev_crc
  && f.header_crc = hcrc
  && f.payload_crc = pcrc
  && f.chain_crc = ccrc

let is_valid_at ~valid_at (f : t) : bool =
  f.valid_from_ms <= valid_at
  && match f.valid_to_ms with None -> true | Some vt -> valid_at < vt

let encode_record (f : t) : string =
  let buf = Buffer.create (160 + String.length f.payload) in
  Buffer.add_string buf (match f.format with Legacy_v1 -> record_magic_v1 | Current -> record_magic);
  put_string buf f.lineage;
  put_string buf f.stream;
  put_i64_be buf f.epoch;
  put_i64_be buf f.lsn;
  put_string buf f.request_id;
  put_opt_i64 buf f.prev_key_lsn;
  put_i64_be buf f.rev;
  put_i64_be buf f.commit_ts_ms;
  put_i64_be buf f.valid_from_ms;
  put_opt_i64 buf f.valid_to_ms;
  put_string buf f.entity_type;
  put_string buf f.key;
  put_kind buf f.kind;
  put_provenance buf f.format ~schema:f.schema ~author:f.author ~basis:f.basis;
  put_refs buf f.refs;
  put_string buf f.payload;
  put_i32_be buf f.header_crc;
  put_i32_be buf f.payload_crc;
  put_i32_be buf f.prev_frame_crc;
  put_i32_be buf f.chain_crc;
  Buffer.contents buf

let decode_record (data : string) : (t, string) result =
  let r = make_reader data in
  let* magic = read_bytes_exact r (String.length record_magic) in
  let format =
    if magic = record_magic then Some Current
    else if magic = record_magic_v1 then Some Legacy_v1
    else None
  in
  match format with
  | None -> Error "invalid frame magic or unsupported version"
  | Some format ->
    let* lineage = read_string r in
    let* stream = read_string r in
    let* epoch = read_i64_be r in
    let* lsn = read_i64_be r in
    let* request_id = read_string r in
    let* prev_key_lsn = read_opt_i64 r in
    let* rev = read_i64_be r in
    let* commit_ts_ms = read_i64_be r in
    let* valid_from_ms = read_i64_be r in
    let* valid_to_ms = read_opt_i64 r in
    let* entity_type = read_string r in
    let* key = read_string r in
    let* kind = read_kind r in
    let* schema, author, basis = read_provenance r format in
    let* refs = read_refs r in
    let* payload = read_string r in
    let* header_crc = read_i32_be r in
    let* payload_crc = read_i32_be r in
    let* prev_frame_crc = read_i32_be r in
    let* chain_crc = read_i32_be r in
    if r.pos <> r.len then
      Error (Printf.sprintf "trailing bytes after frame: %d unread" (r.len - r.pos))
    else
      Ok
        {
          format;
          lineage;
          stream;
          epoch;
          lsn;
          request_id;
          prev_key_lsn;
          rev;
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
          header_crc;
          payload_crc;
          prev_frame_crc;
          chain_crc;
        }

let digest_material (f : t) : string =
  let canonical = encode_record f in
  Digest.BLAKE256.to_hex (Digest.BLAKE256.string canonical)
